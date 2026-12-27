!< foresight_volume, 3D uniform volume pooling from AMR meshes, IRIS volume filters, slice revolution, and plane meshing.
module foresight_volume
!< foresight_volume, 3D uniform volume pooling from AMR meshes, IRIS volume filters, slice revolution, and plane meshing.
!<
!< Implements the complete pure-Fortran equivalent of IRIS's `album3d_volume.py` and `album3d_volume_render.py` volume
!< preparation pipeline:
!< - `pool_mesh`: max- or average-pool any derived field (e.g. `grad(r)`) across multi-level AMR blocks onto a uniform
!<   3D grid (finer blocks reduced per target cell so thin shocks preserve their peak; coarser blocks repeated).
!< - `clean_body_radius` / `clean_body_surface`: remove the immersed-boundary stair-stepped skin around axisymmetric or
!<   arbitrary STL bodies.
!< - `gaussian_blur`: separable 3D Gaussian blur with edge padding (parity with `album3d_volume_render.py:blur`).
!< - `percentile`: exact linear-interpolated percentile (e.g. 99.8th percentile of positive voxels).
!< - `to_u8`: log-scale (`log(1 + k*g/gmax)/log(1+k)`), downstream cosine fade-out, 8-bit quantization, and optional
!<   quarter-to-full mirroring along `y` and `z`.
!< - `detect_bow_band`: meridian-plane outermost strong shock sheet with 7-point running median along `x` and cylindrical
!<   `+-width` band mask for camera-azimuth wedge cutaways.
!< - `revolve_slice`: axisymmetric `(x, r) -> (x, y, z)` revolution with linear radial interpolation.
!< - `plane_to_mesh` / `oblique_to_mesh`: convert `mesh_plane` / `mesh_oblique_plane` into indexed `isosurface_object`
!<   meshes for 3D rendering.
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite
use foresight_isosurface, only : isosurface_object
use foresight_mesh, only : mesh_object
use foresight_mesh_fields, only : field_expression
use foresight_mesh_slice, only : mesh_oblique_plane, mesh_plane
use foresight_sort, only : sort_r8
use foresight_surface, only : surface_object
use penf, only : I1P, I4P, I8P, R4P, R8P

implicit none
private
public :: oblique_to_mesh
public :: plane_to_mesh
public :: volume_object

type :: vol_blk_buf
   !< Per-block scratch array for deterministic OpenMP block-parallel pooling.
   real(R8P), allocatable :: fv(:,:,:)
endtype vol_blk_buf

type :: volume_object
   !< Uniform 3D scalar volume with optional 8-bit quantized render buffer and bow-shock band mask.
   integer(I4P)              :: nx = 0_I4P       !< Grid cells along x.
   integer(I4P)              :: ny = 0_I4P       !< Grid cells along y.
   integer(I4P)              :: nz = 0_I4P       !< Grid cells along z.
   real(R8P)                 :: lo(3) = 0.0_R8P  !< Low corner of cell `(1, 1, 1)`.
   real(R8P)                 :: spacing(3) = 0.0_R8P !< Cell sizes `(dx, dy, dz)`.
   real(R4P),    allocatable :: v(:,:,:)         !< Floating-point scalar volume `(nx, ny, nz)`.
   integer(I1P), allocatable :: u8(:,:,:)        !< Unsigned 8-bit quantized volume (0..255 packed in `I1P`).
   logical,      allocatable :: bow_band(:,:,:)  !< Optional mask for camera-azimuth bow-shock wedge cutaway.
   contains
      procedure, pass(self) :: free               !< Release all volume arrays.
      procedure, pass(self) :: init               !< Allocate zeroed float volume `(nx, ny, nz)`.
      procedure, pass(self) :: u8_at              !< Read unsigned 8-bit value `0..255` at `(i, j, k)`.
      procedure, pass(self) :: center             !< Cell-center coordinate along `axis` at 1-based index `idx`.
      procedure, pass(self) :: pool_mesh          !< Max- or avg-pool an AMR `mesh_object` field onto uniform grid.
      procedure, pass(self) :: clean_body_radius  !< Zero immersed-boundary skin inside `r < rb(x) + skin_cells*dx`.
      procedure, pass(self) :: clean_body_surface !< Zero immersed-boundary skin within `skin_cells*ds` of STL `surf`.
      procedure, pass(self) :: gaussian_blur      !< Separable 3D Gaussian blur with edge padding.
      procedure, pass(self) :: percentile         !< Linear-interpolated percentile (optionally positive voxels only).
      procedure, pass(self) :: to_u8              !< Log-scale, cosine fade-out, quantize to `u8`, optionally mirror.
      procedure, pass(self) :: detect_bow_band    !< Detect meridian bow-shock sheet and populate `bow_band`.
      procedure, pass(self) :: revolve_slice      !< Revolve 2D meridian slice `(nx, nr)` about x-axis onto 3D volume.
endtype volume_object

contains
   pure subroutine free(self)
   !< Release all allocated volume buffers.
   class(volume_object), intent(inout) :: self !< Volume.

   self%nx = 0_I4P ; self%ny = 0_I4P ; self%nz = 0_I4P
   self%lo = 0.0_R8P ; self%spacing = 0.0_R8P
   if (allocated(self%v)) deallocate(self%v)
   if (allocated(self%u8)) deallocate(self%u8)
   if (allocated(self%bow_band)) deallocate(self%bow_band)
   endsubroutine free

   subroutine init(self, nx, ny, nz, lo, spacing)
   !< Initialize an `(nx, ny, nz)` zeroed floating-point volume.
   class(volume_object), intent(inout) :: self       !< Volume.
   integer(I4P),         intent(in)    :: nx, ny, nz !< Dimensions.
   real(R8P),            intent(in)    :: lo(3)      !< Low domain corner.
   real(R8P),            intent(in)    :: spacing(3) !< Cell sizes.

   call self%free()
   self%nx = max(nx, 0_I4P) ; self%ny = max(ny, 0_I4P) ; self%nz = max(nz, 0_I4P)
   self%lo = lo
   self%spacing = spacing
   if (self%nx > 0_I4P .and. self%ny > 0_I4P .and. self%nz > 0_I4P) then
      allocate(self%v(self%nx, self%ny, self%nz))
      self%v = 0.0_R4P
   endif
   endsubroutine init

   pure function u8_at(self, i, j, k) result(val)
   !< Unsigned 8-bit value (`0..255`) stored in `self%u8(i, j, k)`.
   class(volume_object), intent(in) :: self    !< Volume.
   integer(I4P),         intent(in) :: i, j, k !< 1-based voxel indices.
   integer(I4P)                     :: val     !< Value `0..255`.

   val = iand(int(self%u8(i, j, k), I4P), 255_I4P)
   endfunction u8_at

   pure function center(self, axis, idx) result(x)
   !< Cell-center coordinate along `axis` (1..3) for 1-based cell `idx`.
   class(volume_object), intent(in) :: self      !< Volume.
   integer(I4P),         intent(in) :: axis, idx !< Axis & index.
   real(R8P)                        :: x         !< Coordinate.

   x = self%lo(axis) + (real(idx, R8P) - 0.5_R8P) * self%spacing(axis)
   endfunction center

   subroutine pool_mesh(self, mesh, expr, lo, hi, spacing, iostat, iomsg, mode)
   !< Pool derived field `expr` across all AMR blocks of `mesh` onto uniform grid `[lo, hi]` with cell size `spacing`.
   !<
   !< Matches IRIS `album3d_volume.py:pool_file` semantics:
   !< - `mode = 'max'` (default): finer block cells reduce by maximum over each target cell (preserving thin shock peaks);
   !<   coarser block cells are repeated over the target cells they cover.
   !< - `mode = 'avg'`: volume-weighted arithmetic average over all contributing block cells per target cell.
   class(volume_object),          intent(inout)        :: self       !< Output volume.
   type(mesh_object),             intent(in)           :: mesh       !< Input AMR mesh.
   character(len=*),              intent(in)           :: expr       !< Field expression (e.g. `'grad(r)'`).
   real(R8P),                     intent(in)           :: lo(3)      !< Target box low corner.
   real(R8P),                     intent(in)           :: hi(3)      !< Target box high corner.
   real(R8P),                     intent(in)           :: spacing(3) !< Target voxel spacing `(sx, sy, sz)`.
   integer(I4P),                  intent(out)          :: iostat     !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg      !< Error message.
   character(len=*),              intent(in), optional :: mode       !< `'max'` (default) or `'avg'`.
   type(field_expression)                              :: f_expr     !< Compiled field.
   logical                                             :: is_avg     !< Average pooling flag.
   integer(I4P)                                        :: nt(3), nb, b, c(3), g1(3), win(2,3), v_lo(3), layers(2,3)
   integer(I4P)                                        :: i, j, k, ti, tj, tk, ti0, ti1, tj0, tj1, tk0, tk1, a
   integer(I4P)                                        :: ii, jj, kk, off(3), kf(3), kc(3), bi, bj, bk
   real(R8P),    allocatable                           :: fv(:,:,:)  !< Interior block field values.
   real(R8P),    allocatable                           :: acc(:,:,:) !< Average sum buffer.
   integer(I4P), allocatable                           :: cnt(:,:,:) !< Average count buffer.
   logical,      allocatable                           :: hit(:,:,:) !< Whether max voxel was written.
   real(R8P)                                           :: blo(3), bhi(3), bsp(3), q(3), x0, x1, y0, y1, z0, z1, val
   logical                                             :: aligned_pow2, par_ok, dummy_os
   integer(I4P), allocatable                           :: act(:), blk_ios(:)
   integer(I4P)                                        :: nact, idx
   type(vol_blk_buf), allocatable                      :: bufs(:)

   call self%free()
   iostat = 0_I4P
   iomsg = ''
   if (.not. allocated(mesh%blocks)) then
      call fail('pool_mesh: mesh has no blocks', iostat, iomsg)
      return
   endif
   nb = size(mesh%blocks, kind=I4P)
   if (nb < 1_I4P) then
      call fail('pool_mesh: mesh has no blocks', iostat, iomsg)
      return
   endif
   if (any(spacing <= 0.0_R8P) .or. any(hi <= lo)) then
      call fail('pool_mesh: spacing must be positive and hi > lo', iostat, iomsg)
      return
   endif

   is_avg = .false.
   if (present(mode)) then
      if (trim(adjustl(mode)) == 'avg' .or. trim(adjustl(mode)) == 'mean') is_avg = .true.
   endif

   call f_expr%compile(expr, mesh, iostat, iomsg)
   if (iostat /= 0_I4P) return

   do a = 1_I4P, 3_I4P
      nt(a) = max(1_I4P, int(ceiling((hi(a) - lo(a)) / spacing(a) - 1.0e-9_R8P), I4P))
   enddo
   call self%init(nt(1), nt(2), nt(3), lo, spacing)
   if (is_avg) then
      allocate(acc(nt(1), nt(2), nt(3)), cnt(nt(1), nt(2), nt(3)))
      acc = 0.0_R8P ; cnt = 0_I4P
   else
      allocate(hit(nt(1), nt(2), nt(3)))
      hit = .false.
   endif

   allocate(act(nb))
   nact = 0_I4P
   do b = 1_I4P, nb
      blo = mesh%blocks(b)%lo
      bhi = mesh%blocks(b)%hi
      if (any(bhi <= lo) .or. any(blo >= lo + real(nt, R8P) * spacing)) cycle
      nact = nact + 1_I4P
      act(nact) = b
   enddo

   par_ok = (nact >= 2_I4P) .and. f_expr%is_parallel_safe()
   if (par_ok) then
      allocate(bufs(nact), blk_ios(nact))
      blk_ios = 0_I4P
      !$omp parallel do default(none) shared(nact, act, mesh, f_expr, bufs, blk_ios) &
      !$omp private(idx, b, c, g1, win, v_lo, layers, dummy_os) schedule(dynamic, 1)
      do idx = 1_I4P, nact
         b = act(idx)
         c = mesh%blocks(b)%cells
         g1 = mesh%blocks(b)%ghosts(1, :)
         win(1, :) = g1 + 1_I4P
         win(2, :) = g1 + c
         call f_expr%on_block_window_numeric(mesh, b, win, bufs(idx)%fv, v_lo, layers, blk_ios(idx), dummy_os)
      enddo
      !$omp end parallel do
   endif

   do idx = 1_I4P, nact
      b = act(idx)
      blo = mesh%blocks(b)%lo
      bhi = mesh%blocks(b)%hi
      c = mesh%blocks(b)%cells
      g1 = mesh%blocks(b)%ghosts(1, :)
      win(1, :) = g1 + 1_I4P
      win(2, :) = g1 + c
      if (par_ok) then
         if (blk_ios(idx) /= 0_I4P) then
            call f_expr%on_block_window(mesh, b, win, fv, v_lo, layers, iostat, iomsg)
            return
         endif
         call move_alloc(bufs(idx)%fv, fv)
      else
         call f_expr%on_block_window(mesh, b, win, fv, v_lo, layers, iostat, iomsg)
         if (iostat /= 0_I4P) return
      endif

      bsp = mesh%blocks(b)%spacing
      q = spacing / bsp
      ! Fast path: uniform block aligned with target grid by integer refinement/coarsening ratio
      aligned_pow2 = .true.
      do a = 1_I4P, 3_I4P
         if (q(a) >= 1.0_R8P - 1.0e-9_R8P) then
            kf(a) = max(1_I4P, nint(q(a), I4P))
            kc(a) = 1_I4P
            if (abs(q(a) - real(kf(a), R8P)) > 1.0e-6_R8P) aligned_pow2 = .false.
         else
            kf(a) = 1_I4P
            kc(a) = max(1_I4P, nint(1.0_R8P / q(a), I4P))
            if (abs(1.0_R8P / q(a) - real(kc(a), R8P)) > 1.0e-6_R8P) aligned_pow2 = .false.
         endif
         if (abs((blo(a) - lo(a)) / spacing(a) - real(nint((blo(a) - lo(a)) / spacing(a)), R8P)) > 1.0e-5_R8P) then
            aligned_pow2 = .false.
         endif
      enddo

      if (aligned_pow2 .and. all(kf == kf(1)) .and. all(kc == kc(1))) then
         off = nint((blo - lo) / spacing, I4P)
         if (kf(1) >= 1_I4P .and. kc(1) == 1_I4P) then
            ! Block finer than (or equal to) target grid: reduce k x k x k block cells into each target voxel
            do k = 1_I4P, c(3)
               tk = off(3) + (k - 1_I4P) / kf(3) + 1_I4P
               if (tk < 1_I4P .or. tk > nt(3)) cycle
               do j = 1_I4P, c(2)
                  tj = off(2) + (j - 1_I4P) / kf(2) + 1_I4P
                  if (tj < 1_I4P .or. tj > nt(2)) cycle
                  do i = 1_I4P, c(1)
                     ti = off(1) + (i - 1_I4P) / kf(1) + 1_I4P
                     if (ti < 1_I4P .or. ti > nt(1)) cycle
                     val = fv(i, j, k)
                     if (.not. ieee_is_finite(val)) cycle
                     if (is_avg) then
                        acc(ti, tj, tk) = acc(ti, tj, tk) + val
                        cnt(ti, tj, tk) = cnt(ti, tj, tk) + 1_I4P
                     else
                        if (.not. hit(ti, tj, tk)) then
                           self%v(ti, tj, tk) = real(val, R4P)
                           hit(ti, tj, tk) = .true.
                        else
                           self%v(ti, tj, tk) = max(self%v(ti, tj, tk), real(val, R4P))
                        endif
                     endif
                  enddo
               enddo
            enddo
         else
            ! Block coarser than target grid: repeat each block cell over kc x kc x kc target voxels
            do k = 1_I4P, c(3)
               tk0 = max(1_I4P, off(3) + (k - 1_I4P) * kc(3) + 1_I4P)
               tk1 = min(nt(3), off(3) + k * kc(3))
               if (tk1 < tk0) cycle
               do j = 1_I4P, c(2)
                  tj0 = max(1_I4P, off(2) + (j - 1_I4P) * kc(2) + 1_I4P)
                  tj1 = min(nt(2), off(2) + j * kc(2))
                  if (tj1 < tj0) cycle
                  do i = 1_I4P, c(1)
                     ti0 = max(1_I4P, off(1) + (i - 1_I4P) * kc(1) + 1_I4P)
                     ti1 = min(nt(1), off(1) + i * kc(1))
                     if (ti1 < ti0) cycle
                     val = fv(i, j, k)
                     if (.not. ieee_is_finite(val)) cycle
                     if (is_avg) then
                        acc(ti0:ti1, tj0:tj1, tk0:tk1) = acc(ti0:ti1, tj0:tj1, tk0:tk1) + val
                        cnt(ti0:ti1, tj0:tj1, tk0:tk1) = cnt(ti0:ti1, tj0:tj1, tk0:tk1) + 1_I4P
                     else
                        do kk = tk0, tk1
                           do jj = tj0, tj1
                              do ii = ti0, ti1
                                 if (.not. hit(ii, jj, kk)) then
                                    self%v(ii, jj, kk) = real(val, R4P)
                                    hit(ii, jj, kk) = .true.
                                 else
                                    self%v(ii, jj, kk) = max(self%v(ii, jj, kk), real(val, R4P))
                                 endif
                              enddo
                           enddo
                        enddo
                     endif
                  enddo
               enddo
            enddo
         endif
      else
         ! General overlap mapping for arbitrary block alignments or rectilinear spacing
         do bk = 1_I4P, c(3)
            z0 = blo(3) + real(bk - 1_I4P, R8P) * bsp(3)
            z1 = blo(3) + real(bk, R8P) * bsp(3)
            tk0 = max(1_I4P, int(floor((z0 - lo(3)) / spacing(3) + 1.0e-9_R8P), I4P) + 1_I4P)
            tk1 = min(nt(3), int(ceiling((z1 - lo(3)) / spacing(3) - 1.0e-9_R8P), I4P))
            if (tk1 < tk0) cycle
            do bj = 1_I4P, c(2)
               y0 = blo(2) + real(bj - 1_I4P, R8P) * bsp(2)
               y1 = blo(2) + real(bj, R8P) * bsp(2)
               tj0 = max(1_I4P, int(floor((y0 - lo(2)) / spacing(2) + 1.0e-9_R8P), I4P) + 1_I4P)
               tj1 = min(nt(2), int(ceiling((y1 - lo(2)) / spacing(2) - 1.0e-9_R8P), I4P))
               if (tj1 < tj0) cycle
               do bi = 1_I4P, c(1)
                  x0 = blo(1) + real(bi - 1_I4P, R8P) * bsp(1)
                  x1 = blo(1) + real(bi, R8P) * bsp(1)
                  ti0 = max(1_I4P, int(floor((x0 - lo(1)) / spacing(1) + 1.0e-9_R8P), I4P) + 1_I4P)
                  ti1 = min(nt(1), int(ceiling((x1 - lo(1)) / spacing(1) - 1.0e-9_R8P), I4P))
                  if (ti1 < ti0) cycle
                  val = fv(bi, bj, bk)
                  if (.not. ieee_is_finite(val)) cycle
                  if (is_avg) then
                     acc(ti0:ti1, tj0:tj1, tk0:tk1) = acc(ti0:ti1, tj0:tj1, tk0:tk1) + val
                     cnt(ti0:ti1, tj0:tj1, tk0:tk1) = cnt(ti0:ti1, tj0:tj1, tk0:tk1) + 1_I4P
                  else
                     do kk = tk0, tk1
                        do jj = tj0, tj1
                           do ii = ti0, ti1
                              if (.not. hit(ii, jj, kk)) then
                                 self%v(ii, jj, kk) = real(val, R4P)
                                 hit(ii, jj, kk) = .true.
                              else
                                 self%v(ii, jj, kk) = max(self%v(ii, jj, kk), real(val, R4P))
                              endif
                           enddo
                        enddo
                     enddo
                  endif
               enddo
            enddo
         enddo
      endif
   enddo

   if (is_avg) then
      do k = 1_I4P, nt(3)
         do j = 1_I4P, nt(2)
            do i = 1_I4P, nt(1)
               if (cnt(i, j, k) > 0_I4P) self%v(i, j, k) = real(acc(i, j, k) / real(cnt(i, j, k), R8P), R4P)
            enddo
         enddo
      enddo
   endif
   endsubroutine pool_mesh

   subroutine clean_body_radius(self, rb, skin_cells)
   !< Zero voxels inside `sqrt(y^2 + z^2) < rb(i) + skin_cells * spacing(1)` wherever `rb(i) > 0` (IRIS `Field.clean`).
   class(volume_object), intent(inout)        :: self       !< Volume.
   real(R8P),            intent(in)           :: rb(:)      !< Axisymmetric body radius per x-column `(nx)`.
   real(R8P),            intent(in), optional :: skin_cells !< Skin thickness in cells (default `2.5`).
   real(R8P)                                  :: skin, r_lim, y, z, r !< Distances.
   integer(I4P)                               :: i, j, k    !< Indices.

   if (.not. allocated(self%v)) return
   skin = 2.5_R8P
   if (present(skin_cells)) skin = max(skin_cells, 0.0_R8P)
   do k = 1_I4P, self%nz
      z = self%center(3_I4P, k)
      do j = 1_I4P, self%ny
         y = self%center(2_I4P, j)
         r = hypot(y, z)
         do i = 1_I4P, min(self%nx, size(rb, kind=I4P))
            if (rb(i) <= 0.0_R8P) cycle
            r_lim = rb(i) + skin * self%spacing(1)
            if (r < r_lim) self%v(i, j, k) = 0.0_R4P
         enddo
      enddo
   enddo
   endsubroutine clean_body_radius

   subroutine clean_body_surface(self, surf, skin_cells)
   !< Zero voxels within `skin_cells * minval(spacing)` of a closed 3D STL `surface_object` (AABB-culled BVH).
   class(volume_object), intent(inout)        :: self       !< Volume.
   type(surface_object), intent(in)           :: surf       !< 3D STL surface with BVH.
   real(R8P),            intent(in), optional :: skin_cells !< Skin thickness in cells (default `2.5`).
   real(R8P)                                  :: skin, pad, p(3) !< Skin distance & voxel center.
   integer(I4P)                               :: i0, i1, j0, j1, k0, k1, i, j, k !< Culled bounds.

   if (.not. allocated(self%v) .or. surf%n_triangles < 1_I4P) return
   skin = 2.5_R8P
   if (present(skin_cells)) skin = max(skin_cells, 0.0_R8P)
   pad = skin * minval(self%spacing)
   i0 = max(1_I4P, int(floor((surf%lo(1) - pad - self%lo(1)) / self%spacing(1)), I4P) + 1_I4P)
   i1 = min(self%nx, int(ceiling((surf%hi(1) + pad - self%lo(1)) / self%spacing(1)), I4P))
   j0 = max(1_I4P, int(floor((surf%lo(2) - pad - self%lo(2)) / self%spacing(2)), I4P) + 1_I4P)
   j1 = min(self%ny, int(ceiling((surf%hi(2) + pad - self%lo(2)) / self%spacing(2)), I4P))
   k0 = max(1_I4P, int(floor((surf%lo(3) - pad - self%lo(3)) / self%spacing(3)), I4P) + 1_I4P)
   k1 = min(self%nz, int(ceiling((surf%hi(3) + pad - self%lo(3)) / self%spacing(3)), I4P))
   if (i1 < i0 .or. j1 < j0 .or. k1 < k0) return

   do k = k0, k1
      p(3) = self%center(3_I4P, k)
      do j = j0, j1
         p(2) = self%center(2_I4P, j)
         do i = i0, i1
            p(1) = self%center(1_I4P, i)
            if (surf%signed_distance(p) <= pad) self%v(i, j, k) = 0.0_R4P
         enddo
      enddo
   enddo
   endsubroutine clean_body_surface

   subroutine gaussian_blur(self, sigma)
   !< Separable 3D Gaussian blur with clamped edge padding (exact parity with `album3d_volume_render.py:blur`).
   class(volume_object), intent(inout) :: self      !< Volume.
   real(R8P),            intent(in)    :: sigma     !< Standard deviation in grid cells (e.g. `0.65`).
   integer(I4P)                        :: rad, m, i, j, k, ii, jj, kk !< Kernel radius & indices.
   real(R8P), allocatable              :: ker(:)    !< 1D normalized Gaussian weights.
   real(R4P), allocatable              :: tmp(:,:,:) !< Scratch volume.
   real(R8P)                           :: acc       !< Accumulator.

   if (.not. allocated(self%v) .or. sigma <= 0.0_R8P) return
   rad = int(3.0_R8P * sigma, I4P) + 1_I4P
   allocate(ker(-rad:rad))
   do m = -rad, rad
      ker(m) = exp(-0.5_R8P * (real(m, R8P) / sigma)**2)
   enddo
   ker = ker / sum(ker)
   allocate(tmp(self%nx, self%ny, self%nz))

   ! Pass 1: blur along X
   if (self%nx > 1_I4P) then
      !$omp parallel do default(none) shared(self, ker, rad, tmp) private(k, j, i, m, ii, acc) schedule(static)
      do k = 1_I4P, self%nz
         do j = 1_I4P, self%ny
            do i = 1_I4P, self%nx
               acc = 0.0_R8P
               do m = -rad, rad
                  ii = min(max(i + m, 1_I4P), self%nx)
                  acc = acc + ker(m) * real(self%v(ii, j, k), R8P)
               enddo
               tmp(i, j, k) = real(acc, R4P)
            enddo
         enddo
      enddo
      !$omp end parallel do
      self%v = tmp
   endif

   ! Pass 2: blur along Y
   if (self%ny > 1_I4P) then
      !$omp parallel do default(none) shared(self, ker, rad, tmp) private(k, j, i, m, jj, acc) schedule(static)
      do k = 1_I4P, self%nz
         do j = 1_I4P, self%ny
            do i = 1_I4P, self%nx
               acc = 0.0_R8P
               do m = -rad, rad
                  jj = min(max(j + m, 1_I4P), self%ny)
                  acc = acc + ker(m) * real(self%v(i, jj, k), R8P)
               enddo
               tmp(i, j, k) = real(acc, R4P)
            enddo
         enddo
      enddo
      !$omp end parallel do
      self%v = tmp
   endif

   ! Pass 3: blur along Z
   if (self%nz > 1_I4P) then
      !$omp parallel do default(none) shared(self, ker, rad, tmp) private(k, j, i, m, kk, acc) schedule(static)
      do k = 1_I4P, self%nz
         do j = 1_I4P, self%ny
            do i = 1_I4P, self%nx
               acc = 0.0_R8P
               do m = -rad, rad
                  kk = min(max(k + m, 1_I4P), self%nz)
                  acc = acc + ker(m) * real(self%v(i, j, kk), R8P)
               enddo
               tmp(i, j, k) = real(acc, R4P)
            enddo
         enddo
      enddo
      !$omp end parallel do
      self%v = tmp
   endif
   endsubroutine gaussian_blur

   function percentile(self, p, positive_only) result(q)
   !< Exact linear-interpolated percentile `p` in `[0, 100]` of `self%v` (matching `numpy.percentile`).
   class(volume_object), intent(in)           :: self          !< Volume.
   real(R8P),            intent(in)           :: p             !< Percentile `0..100` (e.g. `99.8`).
   logical,              intent(in), optional :: positive_only !< Consider only `v > 0` (default `.true.`).
   real(R8P)                                  :: q             !< Percentile value.
   logical                                    :: pos_only      !< Filter flag.
   integer(I4P)                               :: i, j, k, n, cnt, idx0, idx1 !< Counters.
   real(R8P), allocatable                     :: vals(:) !< Collected & sorted values.
   real(R8P)                                  :: pos, frac, val !< Interpolation position.

   q = 0.0_R8P
   if (.not. allocated(self%v)) return
   pos_only = .true.
   if (present(positive_only)) pos_only = positive_only

   cnt = 0_I4P
   do k = 1_I4P, self%nz
      do j = 1_I4P, self%ny
         do i = 1_I4P, self%nx
            val = real(self%v(i, j, k), R8P)
            if (.not. ieee_is_finite(val)) cycle
            if (pos_only .and. val <= 0.0_R8P) cycle
            cnt = cnt + 1_I4P
         enddo
      enddo
   enddo
   if (cnt < 1_I4P) return

   allocate(vals(cnt))
   n = 0_I4P
   do k = 1_I4P, self%nz
      do j = 1_I4P, self%ny
         do i = 1_I4P, self%nx
            val = real(self%v(i, j, k), R8P)
            if (.not. ieee_is_finite(val)) cycle
            if (pos_only .and. val <= 0.0_R8P) cycle
            n = n + 1_I4P
            vals(n) = val
         enddo
      enddo
   enddo
   call sort_r8(vals)
   pos = min(max(p, 0.0_R8P), 100.0_R8P) * 0.01_R8P * real(cnt - 1_I4P, R8P)
   idx0 = int(floor(pos), I4P) + 1_I4P
   idx1 = min(idx0 + 1_I4P, cnt)
   frac = pos - real(idx0 - 1_I4P, R8P)
   q = (1.0_R8P - frac) * vals(idx0) + frac * vals(idx1)
   endfunction percentile

   subroutine to_u8(self, gmax, k_log, fade_len, mirror_y, mirror_z)
   !< Convert `self%v` to 8-bit `self%u8` with log scaling, downstream cosine fade-out, and optional mirroring.
   !<
   !< Matches IRIS `album3d_volume_render.py:Field.u8`:
   !< `val = log(1 + k_log * clamp(v / gmax, 0, 1)) / log(1 + k_log) * fade(x)`, quantized to `0..255`.
   !< When `mirror_y=.true.` and/or `mirror_z=.true.`, mirrors `self%u8` (and updates `self%ny`/`self%nz`/`self%lo`).
   class(volume_object), intent(inout)        :: self      !< Volume.
   real(R8P),            intent(in)           :: gmax      !< Reference upper scale (> 0).
   real(R8P),            intent(in), optional :: k_log     !< Log-compression factor (default `20.0`; `<=0` linear).
   real(R8P),            intent(in), optional :: fade_len  !< Downstream x-fade length (default `0.0`, IRIS `0.6`).
   logical,              intent(in), optional :: mirror_y  !< Mirror y `[0, +R]` to `[-R, +R]` (default `.false.`).
   logical,              intent(in), optional :: mirror_z  !< Mirror z `[0, +R]` to `[-R, +R]` (default `.false.`).
   real(R8P), parameter                       :: PI = acos(-1.0_R8P)
   real(R8P)                                  :: kl, fl, inv_g, inv_lk, x1, xi, t, val !< Scales.
   real(R8P),    allocatable                  :: fade(:)   !< Downstream fade factor per x-column.
   integer(I1P), allocatable                  :: q(:,:,:), full(:,:,:) !< Quantized arrays.
   logical                                    :: my, mz    !< Mirror flags.
   integer(I4P)                               :: i, j, k, iv, ny0, nz0 !< Counters.

   if (.not. allocated(self%v)) return
   kl = 20.0_R8P ; if (present(k_log)) kl = k_log
   fl = 0.0_R8P  ; if (present(fade_len)) fl = max(fade_len, 0.0_R8P)
   my = .false.  ; if (present(mirror_y)) my = mirror_y
   mz = .false.  ; if (present(mirror_z)) mz = mirror_z

   inv_g = 1.0_R8P / max(gmax, 1.0e-30_R8P)
   inv_lk = 1.0_R8P / log(1.0_R8P + max(kl, 1.0e-30_R8P))

   allocate(fade(self%nx))
   x1 = self%lo(1) + real(self%nx, R8P) * self%spacing(1)
   do i = 1_I4P, self%nx
      if (fl > 0.0_R8P) then
         xi = self%center(1_I4P, i)
         if (xi > x1 - fl) then
            t = min(1.0_R8P, max(0.0_R8P, (xi - (x1 - fl)) / fl))
            fade(i) = 0.5_R8P * (1.0_R8P + cos(PI * t))
         else
            fade(i) = 1.0_R8P
         endif
      else
         fade(i) = 1.0_R8P
      endif
   enddo

   ny0 = self%ny ; nz0 = self%nz
   allocate(q(self%nx, ny0, nz0))
   !$omp parallel do default(none) shared(self, ny0, nz0, inv_g, kl, inv_lk, fade, q) private(k, j, i, val, iv) schedule(static)
   do k = 1_I4P, nz0
      do j = 1_I4P, ny0
         do i = 1_I4P, self%nx
            val = min(1.0_R8P, max(0.0_R8P, real(self%v(i, j, k), R8P) * inv_g))
            if (kl > 0.0_R8P) val = log(1.0_R8P + kl * val) * inv_lk
            iv = min(255_I4P, max(0_I4P, nint(255.0_R8P * val * fade(i), I4P)))
            if (iv > 127_I4P) then
               q(i, j, k) = int(iv - 256_I4P, I1P)
            else
               q(i, j, k) = int(iv, I1P)
            endif
         enddo
      enddo
   enddo
   !$omp end parallel do

   if (my) then
      allocate(full(self%nx, 2_I4P * ny0, nz0))
      !$omp parallel do default(none) shared(ny0, nz0, full, q) private(k, j) schedule(static)
      do k = 1_I4P, nz0
         do j = 1_I4P, ny0
            full(:, j, k) = q(:, ny0 - j + 1_I4P, k)
            full(:, ny0 + j, k) = q(:, j, k)
         enddo
      enddo
      !$omp end parallel do
      call move_alloc(full, q)
      self%lo(2) = self%lo(2) - real(ny0, R8P) * self%spacing(2)
      self%ny = 2_I4P * ny0
   endif
   if (mz) then
      allocate(full(self%nx, self%ny, 2_I4P * nz0))
      !$omp parallel do default(none) shared(nz0, full, q) private(k) schedule(static)
      do k = 1_I4P, nz0
         full(:, :, k) = q(:, :, nz0 - k + 1_I4P)
         full(:, :, nz0 + k) = q(:, :, k)
      enddo
      !$omp end parallel do
      call move_alloc(full, q)
      self%lo(3) = self%lo(3) - real(nz0, R8P) * self%spacing(3)
      self%nz = 2_I4P * nz0
   endif

   if (allocated(self%u8)) deallocate(self%u8)
   call move_alloc(q, self%u8)
   endsubroutine to_u8

   subroutine detect_bow_band(self, gmax, rb, threshold, min_offset, width, mirrored)
   !< Detect the outermost strong bow-shock sheet in the meridian plane and populate `self%bow_band`.
   !<
   !< Matches IRIS `album3d_volume_render.py:Field.bow_band`:
   !< - Scans meridian slice `k = 1` of quarter-domain `self%v` for outermost `y(j) > rb(i) + min_offset` with
   !<   `v(i, j, 1) > threshold * gmax`.
   !< - Smooths detected radius profile along `x` with a 7-column running median.
   !< - Marks cylindrical band `|hypot(y, z) - med(i)| < width` across the target volume (either quarter or mirrored
   !<   full domain matching `self%ny, self%nz` when `mirrored=.true.`).
   class(volume_object), intent(inout)        :: self       !< Volume (must have quarter `v` populated).
   real(R8P),            intent(in)           :: gmax       !< Reference scale.
   real(R8P),            intent(in), optional :: rb(:)      !< Body radius profile `(nx)` (default 0).
   real(R8P),            intent(in), optional :: threshold  !< Relative threshold (default `0.12`).
   real(R8P),            intent(in), optional :: min_offset !< Minimum clearance above body (default `0.15`).
   real(R8P),            intent(in), optional :: width      !< Band half-width around sheet (default `0.30`).
   logical,              intent(in), optional :: mirrored   !< Size `bow_band` to mirrored `(nx, ny, nz)` of `u8`.
   real(R8P)                                  :: thr, moff, hw, rbi, yj, zk, rr, thresh_v !< Params.
   real(R8P), allocatable                     :: rout(:), med(:), win_v(:) !< Profiles.
   logical,   allocatable                     :: good(:)    !< Valid shock detection per x-column.
   integer(I4P)                               :: nxv, nyv, nzv, nby, nbz, i, j, k, i0, i1, wcnt, m !< Counters.
   logical                                    :: use_mir    !< Mirrored flag.

   if (.not. allocated(self%v)) return
   nxv = size(self%v, 1, kind=I4P)
   nyv = size(self%v, 2, kind=I4P)
   nzv = size(self%v, 3, kind=I4P)
   thr = 0.12_R8P  ; if (present(threshold)) thr = threshold
   moff = 0.15_R8P ; if (present(min_offset)) moff = min_offset
   hw = 0.30_R8P   ; if (present(width)) hw = width
   use_mir = allocated(self%u8)
   if (present(mirrored)) use_mir = mirrored
   thresh_v = thr * gmax

   allocate(rout(nxv), med(nxv), good(nxv))
   rout = 0.0_R8P ; med = 0.0_R8P ; good = .false.
   do i = 1_I4P, nxv
      rbi = 0.0_R8P
      if (present(rb)) then
         if (i <= size(rb, kind=I4P)) rbi = rb(i)
      endif
      do j = nyv, 1_I4P, -1_I4P
         yj = (real(j, R8P) - 0.5_R8P) * self%spacing(2)
         if (yj > rbi + moff .and. real(self%v(i, j, 1), R8P) > thresh_v) then
            rout(i) = yj
            good(i) = .true.
            exit
         endif
      enddo
   enddo

   ! 7-column running median along x
   allocate(win_v(7))
   do i = 1_I4P, nxv
      if (.not. good(i)) cycle
      i0 = max(1_I4P, i - 3_I4P)
      i1 = min(nxv, i + 3_I4P)
      wcnt = 0_I4P
      do m = i0, i1
         if (good(m)) then
            wcnt = wcnt + 1_I4P
            win_v(wcnt) = rout(m)
         endif
      enddo
      if (wcnt > 0_I4P) then
         call sort_r8(win_v(1:wcnt))
         if (mod(wcnt, 2_I4P) == 1_I4P) then
            med(i) = win_v((wcnt + 1_I4P) / 2_I4P)
         else
            med(i) = 0.5_R8P * (win_v(wcnt / 2_I4P) + win_v(wcnt / 2_I4P + 1_I4P))
         endif
      endif
   enddo

   if (use_mir .and. allocated(self%u8)) then
      nby = size(self%u8, 2, kind=I4P)
      nbz = size(self%u8, 3, kind=I4P)
   else
      nby = nyv
      nbz = nzv
   endif
   if (allocated(self%bow_band)) deallocate(self%bow_band)
   allocate(self%bow_band(nxv, nby, nbz))
   self%bow_band = .false.
   do k = 1_I4P, nbz
      zk = self%lo(3) + (real(k, R8P) - 0.5_R8P) * self%spacing(3)
      do j = 1_I4P, nby
         yj = self%lo(2) + (real(j, R8P) - 0.5_R8P) * self%spacing(2)
         rr = hypot(yj, zk)
         do i = 1_I4P, nxv
            if (good(i)) then
               if (abs(rr - med(i)) < hw) self%bow_band(i, j, k) = .true.
            endif
         enddo
      enddo
   enddo
   endsubroutine detect_bow_band

   subroutine revolve_slice(self, slice_xr, lo_x, spacing, full)
   !< Revolve a 2D meridian slice `slice_xr(nx, nr)` (`r >= 0`) about the x-axis onto a 3D uniform volume.
   !<
   !< Matches IRIS `album3d_volume_render.py:revolve` using linear interpolation in `r = hypot(y, z)`:
   !< - `full = .false.` (default): quarter domain `y, z in [0, nr*s]` (`ny = nz = nr`).
   !< - `full = .true.`: full revolution `y, z in [-nr*s, +nr*s]` (`ny = nz = 2*nr`).
   class(volume_object), intent(inout)        :: self          !< Output 3D volume.
   real(R8P),            intent(in)           :: slice_xr(:,:) !< 2D meridian field `(nx, nr)`.
   real(R8P),            intent(in)           :: lo_x          !< Low x corner.
   real(R8P),            intent(in)           :: spacing       !< Uniform cell size `s`.
   logical,              intent(in), optional :: full          !< Full revolution (default `.false.`).
   integer(I4P)                               :: nx, nr, ny, nz, i, j, k, r0, r1 !< Indices.
   real(R8P)                                  :: y, z, r, rq, wr, lo3(3) !< Coords & interp.
   logical                                    :: is_full       !< Full flag.

   nx = size(slice_xr, 1, kind=I4P)
   nr = size(slice_xr, 2, kind=I4P)
   is_full = .false.
   if (present(full)) is_full = full
   if (is_full) then
      ny = 2_I4P * nr ; nz = 2_I4P * nr
      lo3 = [lo_x, -real(nr, R8P) * spacing, -real(nr, R8P) * spacing]
   else
      ny = nr ; nz = nr
      lo3 = [lo_x, 0.0_R8P, 0.0_R8P]
   endif
   call self%init(nx, ny, nz, lo3, [spacing, spacing, spacing])

   do k = 1_I4P, nz
      z = self%center(3_I4P, k)
      do j = 1_I4P, ny
         y = self%center(2_I4P, j)
         r = hypot(y, z)
         rq = min(max(r / spacing - 0.5_R8P, 0.0_R8P), real(nr - 1_I4P, R8P))
         r0 = int(floor(rq), I4P) + 1_I4P
         r1 = min(r0 + 1_I4P, nr)
         wr = rq - real(r0 - 1_I4P, R8P)
         do i = 1_I4P, nx
            self%v(i, j, k) = real((1.0_R8P - wr) * slice_xr(i, r0) + wr * slice_xr(i, r1), R4P)
         enddo
      enddo
   enddo
   endsubroutine revolve_slice

   !--- Slice-to-mesh adapters for 3D rendering ------------------------------------------------------------------------

   subroutine plane_to_mesh(plane, iso, scalar_name)
   !< Convert an axis-aligned `mesh_plane` into an indexed `isosurface_object` sheet for 3D rendering.
   type(mesh_plane),        intent(in)           :: plane       !< Input axis-aligned slice.
   type(isosurface_object), intent(out)          :: iso         !< Output 3D mesh.
   character(len=*),        intent(in), optional :: scalar_name !< Scalar name (default `'slice'`).
   integer(I4P)                                  :: n1, n2, i, j, nt, iv, v00, v10, v01, v11 !< Indices.
   real(R8P),    allocatable                     :: verts(:,:), norms(:,:), scals(:), x1(:), x2(:) !< Mesh arrays.
   integer(I4P), allocatable                     :: tris(:,:)   !< Triangles.
   real(R8P)                                     :: nrm(3), p(3) !< Plane normal & vertex position.
   character(len=:), allocatable                 :: sname       !< Scalar name.

   call iso%free()
   if (.not. allocated(plane%values)) return
   n1 = plane%n(1) ; n2 = plane%n(2)
   if (n1 < 2_I4P .or. n2 < 2_I4P) return
   sname = 'slice' ; if (present(scalar_name)) then
      if (len_trim(scalar_name) > 0) sname = trim(scalar_name)
   endif

   x1 = plane%x(1_I4P)
   x2 = plane%x(2_I4P)
   nrm = 0.0_R8P
   nrm(plane%normal) = 1.0_R8P

   allocate(verts(3, n1 * n2), norms(3, n1 * n2), scals(n1 * n2), tris(3, 2_I4P * (n1 - 1_I4P) * (n2 - 1_I4P)))
   do j = 1_I4P, n2
      do i = 1_I4P, n1
         iv = (j - 1_I4P) * n1 + i
         p(plane%normal) = plane%position
         p(plane%axes(1)) = x1(i)
         p(plane%axes(2)) = x2(j)
         verts(:, iv) = p
         norms(:, iv) = nrm
         scals(iv) = plane%values(i, j)
      enddo
   enddo

   nt = 0_I4P
   do j = 1_I4P, n2 - 1_I4P
      do i = 1_I4P, n1 - 1_I4P
         if (.not. (ieee_is_finite(plane%values(i, j)) .and. ieee_is_finite(plane%values(i + 1_I4P, j)) .and. &
                    ieee_is_finite(plane%values(i, j + 1_I4P)) .and. ieee_is_finite(plane%values(i + 1_I4P, j + 1_I4P)))) cycle
         v00 = (j - 1_I4P) * n1 + i
         v10 = v00 + 1_I4P
         v01 = v00 + n1
         v11 = v01 + 1_I4P
         nt = nt + 1_I4P ; tris(:, nt) = [v00, v10, v11]
         nt = nt + 1_I4P ; tris(:, nt) = [v00, v11, v01]
      enddo
   enddo
   if (nt > 0_I4P) call iso%set_mesh(verts, tris(:, 1:nt), normals=norms, scalars=scals, scalar_name=sname)
   endsubroutine plane_to_mesh

   subroutine oblique_to_mesh(oplane, iso, scalar_name)
   !< Convert an arbitrary `mesh_oblique_plane` into an indexed `isosurface_object` sheet for 3D rendering.
   type(mesh_oblique_plane), intent(in)           :: oplane      !< Input oblique slice.
   type(isosurface_object),  intent(out)          :: iso         !< Output 3D mesh.
   character(len=*),         intent(in), optional :: scalar_name !< Scalar name (default `'oblique'`).
   integer(I4P)                                   :: n1, n2, i, j, nt, iv, v00, v10, v01, v11 !< Indices.
   real(R8P),    allocatable                      :: verts(:,:), norms(:,:), scals(:) !< Mesh arrays.
   integer(I4P), allocatable                      :: tris(:,:)   !< Triangles.
   character(len=:), allocatable                  :: sname       !< Scalar name.

   call iso%free()
   if (.not. allocated(oplane%values)) return
   n1 = oplane%n(1) ; n2 = oplane%n(2)
   if (n1 < 2_I4P .or. n2 < 2_I4P) return
   sname = 'oblique' ; if (present(scalar_name)) then
      if (len_trim(scalar_name) > 0) sname = trim(scalar_name)
   endif

   allocate(verts(3, n1 * n2), norms(3, n1 * n2), scals(n1 * n2), tris(3, 2_I4P * (n1 - 1_I4P) * (n2 - 1_I4P)))
   do j = 1_I4P, n2
      do i = 1_I4P, n1
         iv = (j - 1_I4P) * n1 + i
         verts(:, iv) = oplane%point(i, j)
         norms(:, iv) = oplane%normal
         scals(iv) = oplane%values(i, j)
      enddo
   enddo

   nt = 0_I4P
   do j = 1_I4P, n2 - 1_I4P
      do i = 1_I4P, n1 - 1_I4P
         if (.not. (ieee_is_finite(oplane%values(i, j)) .and. ieee_is_finite(oplane%values(i + 1_I4P, j)) .and. &
                    ieee_is_finite(oplane%values(i, j + 1_I4P)) .and. ieee_is_finite(oplane%values(i + 1_I4P, j + 1_I4P)))) cycle
         v00 = (j - 1_I4P) * n1 + i
         v10 = v00 + 1_I4P
         v01 = v00 + n1
         v11 = v01 + 1_I4P
         nt = nt + 1_I4P ; tris(:, nt) = [v00, v10, v11]
         nt = nt + 1_I4P ; tris(:, nt) = [v00, v11, v01]
      enddo
   enddo
   if (nt > 0_I4P) call iso%set_mesh(verts, tris(:, 1:nt), normals=norms, scalars=scals, scalar_name=sname)
   endsubroutine oblique_to_mesh

   pure subroutine fail(msg, iostat, iomsg)
   !< Record an error status and message.
   character(len=*),              intent(in)  :: msg    !< Message.
   integer(I4P),                  intent(out) :: iostat !< Error status (1).
   character(len=:), allocatable, intent(out) :: iomsg  !< Allocated message.

   iostat = 1_I4P
   iomsg = trim(msg)
   endsubroutine fail
endmodule foresight_volume
