!< foresight_isosurface, Marching Cubes 3D isosurface extraction across grids and AMR blocks with .vtp export.
module foresight_isosurface
!< foresight_isosurface, Marching Cubes 3D isosurface extraction across grids and AMR blocks with `.vtp` export.
!<
!< Extracts smooth indexed triangle meshes (`isosurface_object`) from:
!< - uniform 3D scalar arrays (`extract_grid`),
!< - multi-block uniform, rectilinear, curvilinear, and AMR `mesh_object` datasets via `field_expression`
!<   (`extract_mesh`, supporting `q_criterion(u,v,w)`, `lambda2(u,v,w)`, `omega_criterion`, `Mach`, etc.).
!<
!< Features:
!< - $O(N^2)$-memory slab-streaming edge-vertex deduplication (zero duplicate vertices within a block),
!< - smooth unit gradient normals (`-grad(f) / |grad(f)|`, area-weighted fallback where `|grad(f)| ~ 0`),
!< - consistent triangle winding aligned with the gradient normal,
!< - optional secondary scalar interpolation along cut edges (e.g. Q-criterion isosurface colored by helicity),
!< - pure-Fortran `.vtp` (VTK XML PolyData) and `.vtkhdf` PolyData export and round-trip import via `VTKFortran`.
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite
use foresight_format, only : int_str
use foresight_gpu, only : gpu_is_available
use foresight_isosurface_kernels, only : extract_grid_gpu_mc, extract_tets_gpu_mt
use foresight_mesh, only : BLOCK_CURVILINEAR, BLOCK_RECTILINEAR, mesh_block, mesh_object
use foresight_mesh_fields, only : field_expression
use foresight_surface, only : surface_object
use foresight_unstructured, only : VTK_HEXAHEDRON, VTK_PYRAMID, VTK_QUAD, VTK_TETRA, VTK_TRIANGLE, VTK_WEDGE, &
                                   unstructured_mesh_object
use foresight_unstructured_ops, only : eval_unstructured_field, nodal_gradient
use foresight_voxel_tables, only : CUBE_EDGE_FLAGS, TRIANGLE_TABLE, VERTEX_OFFSET
use penf, only : I4P, I8P, R4P, R8P
use vtk_fortran, only : vtk_file

implicit none
private
public :: isosurface_object

integer(I4P), parameter :: MC_EDGE(2, 0:11) = reshape([0, 1, 1, 2, 2, 3, 3, 0, &
                                                       4, 5, 5, 6, 6, 7, 7, 4, &
                                                       0, 4, 1, 5, 2, 6, 3, 7], [2, 12]) !< Cube edge endpoints.

type :: isosurface_object
   !< An indexed 3D triangle mesh with smooth vertex normals and optional per-vertex scalar coloring.
   integer(I4P)                  :: n_vertices  = 0_I4P !< Number of vertices.
   integer(I4P)                  :: n_triangles = 0_I4P !< Number of triangles.
   real(R8P),        allocatable :: vertices(:,:)       !< Vertex positions `(3, n_vertices)`.
   real(R8P),        allocatable :: normals(:,:)        !< Unit vertex normals `(3, n_vertices)`.
   integer(I4P),     allocatable :: triangles(:,:)      !< 1-based triangle vertex indices `(3, n_triangles)`.
   real(R8P),        allocatable :: scalars(:)          !< Optional secondary scalar `(n_vertices)`.
   character(len=:), allocatable :: scalar_name         !< Name of secondary scalar (empty if none).
   real(R8P)                     :: lo(3) = 0.0_R8P     !< Bounding box minimum corner.
   real(R8P)                     :: hi(3) = 0.0_R8P     !< Bounding box maximum corner.
   contains
      procedure, pass(self) :: free            !< Release all allocated mesh arrays.
      procedure, pass(self) :: set_mesh        !< Initialize from vertices, triangles, optional normals and scalars.
      procedure, pass(self) :: compute_normals !< Compute area-weighted smooth unit vertex normals.
      procedure, pass(self) :: update_bounds   !< Recompute `lo` and `hi` bounding box.
      procedure, pass(self) :: area            !< Total triangle surface area.
      procedure, pass(self) :: append          !< Append another `isosurface_object` into `self`.
      procedure, pass(self) :: extract_grid         !< Extract Marching Cubes isosurface on a uniform 3D array.
      procedure, pass(self) :: extract_mesh         !< Extract Marching Cubes isosurface across all blocks of a `mesh_object`.
      procedure, pass(self) :: extract_unstructured !< Extract Marching Tetrahedra isosurface on an `unstructured_mesh_object`.
      procedure, pass(self) :: extract_boundary     !< Extract exterior boundary surface of an `unstructured_mesh_object`.
      procedure, pass(self) :: write_vtp            !< Export to VTK PolyData (`.vtp` or `.vtkhdf`) via `VTKFortran`.
      procedure, pass(self) :: read_vtp        !< Import from VTK PolyData (`.vtp` or `.vtkhdf`) via `VTKFortran`.
      procedure, pass(self) :: to_surface      !< Convert into a `surface_object` (with AABB BVH).
endtype isosurface_object

contains
   pure subroutine free(self)
   !< Release all allocated geometry and attribute arrays.
   class(isosurface_object), intent(inout) :: self !< Isosurface.

   self%n_vertices = 0_I4P
   self%n_triangles = 0_I4P
   self%lo = 0.0_R8P
   self%hi = 0.0_R8P
   if (allocated(self%vertices)) deallocate(self%vertices)
   if (allocated(self%normals)) deallocate(self%normals)
   if (allocated(self%triangles)) deallocate(self%triangles)
   if (allocated(self%scalars)) deallocate(self%scalars)
   if (allocated(self%scalar_name)) deallocate(self%scalar_name)
   endsubroutine free

   subroutine set_mesh(self, vertices, triangles, normals, scalars, scalar_name)
   !< Populate `self` from vertex positions `(3, nv)`, 1-based triangles `(3, nt)`, and optional normals/scalars.
   class(isosurface_object), intent(inout)        :: self           !< Isosurface.
   real(R8P),                intent(in)           :: vertices(:,:)  !< Vertex coordinates `(3, nv)`.
   integer(I4P),             intent(in)           :: triangles(:,:) !< 1-based triangle indices `(3, nt)`.
   real(R8P),                intent(in), optional :: normals(:,:)   !< Unit vertex normals `(3, nv)`.
   real(R8P),                intent(in), optional :: scalars(:)     !< Secondary scalar `(nv)`.
   character(len=*),         intent(in), optional :: scalar_name    !< Secondary scalar name.
   integer(I4P)                                   :: nv, nt         !< Counts.

   call self%free()
   nv = size(vertices, 2, kind=I4P)
   nt = size(triangles, 2, kind=I4P)
   self%n_vertices = nv
   self%n_triangles = nt
   allocate(self%vertices(3, nv), self%normals(3, nv), self%triangles(3, nt))
   if (nv > 0_I4P) self%vertices = vertices(:, 1:nv)
   if (nt > 0_I4P) self%triangles = triangles(:, 1:nt)
   if (present(normals)) then
      if (size(normals, 2, kind=I4P) >= nv .and. nv > 0_I4P) then
         self%normals = normals(:, 1:nv)
         call normalize_vectors(self%normals)
      else
         call self%compute_normals()
      endif
   else
      call self%compute_normals()
   endif
   if (present(scalars)) then
      if (size(scalars, kind=I4P) >= nv .and. nv > 0_I4P) then
         allocate(self%scalars(nv))
         self%scalars = scalars(1:nv)
         if (present(scalar_name)) then
            self%scalar_name = trim(scalar_name)
         else
            self%scalar_name = 'scalar'
         endif
      endif
   endif
   call self%update_bounds()
   endsubroutine set_mesh

   pure subroutine compute_normals(self)
   !< Compute area-weighted smooth unit vertex normals from incident triangles.
   class(isosurface_object), intent(inout) :: self          !< Isosurface.
   integer(I4P)                            :: t, i1, i2, i3 !< Triangle & vertex indices.
   real(R8P)                               :: e1(3), e2(3), fn(3) !< Edges & cross product.

   if (self%n_vertices <= 0_I4P) return
   if (.not. allocated(self%normals)) then
      allocate(self%normals(3, self%n_vertices))
   elseif (size(self%normals, 2, kind=I4P) /= self%n_vertices) then
      deallocate(self%normals)
      allocate(self%normals(3, self%n_vertices))
   endif
   self%normals = 0.0_R8P
   do t = 1_I4P, self%n_triangles
      i1 = self%triangles(1, t)
      i2 = self%triangles(2, t)
      i3 = self%triangles(3, t)
      if (i1 < 1_I4P .or. i1 > self%n_vertices) cycle
      if (i2 < 1_I4P .or. i2 > self%n_vertices) cycle
      if (i3 < 1_I4P .or. i3 > self%n_vertices) cycle
      e1 = self%vertices(:, i2) - self%vertices(:, i1)
      e2 = self%vertices(:, i3) - self%vertices(:, i1)
      fn = cross3(e1, e2)
      self%normals(:, i1) = self%normals(:, i1) + fn
      self%normals(:, i2) = self%normals(:, i2) + fn
      self%normals(:, i3) = self%normals(:, i3) + fn
   enddo
   call normalize_vectors(self%normals)
   endsubroutine compute_normals

   pure subroutine update_bounds(self)
   !< Recompute `self%lo` and `self%hi` from `self%vertices`.
   class(isosurface_object), intent(inout) :: self !< Isosurface.
   integer(I4P)                            :: i    !< Counter.

   if (self%n_vertices <= 0_I4P .or. .not. allocated(self%vertices)) then
      self%lo = 0.0_R8P
      self%hi = 0.0_R8P
      return
   endif
   self%lo = huge(1.0_R8P)
   self%hi = -huge(1.0_R8P)
   do i = 1_I4P, self%n_vertices
      self%lo = min(self%lo, self%vertices(:, i))
      self%hi = max(self%hi, self%vertices(:, i))
   enddo
   endsubroutine update_bounds

   pure function area(self) result(a)
   !< Total surface area of all triangles in `self`.
   class(isosurface_object), intent(in) :: self          !< Isosurface.
   real(R8P)                            :: a             !< Total area.
   integer(I4P)                         :: t, i1, i2, i3 !< Counters.
   real(R8P)                            :: e1(3), e2(3), c(3) !< Edges & cross.

   a = 0.0_R8P
   if (self%n_triangles <= 0_I4P) return
   do t = 1_I4P, self%n_triangles
      i1 = self%triangles(1, t)
      i2 = self%triangles(2, t)
      i3 = self%triangles(3, t)
      e1 = self%vertices(:, i2) - self%vertices(:, i1)
      e2 = self%vertices(:, i3) - self%vertices(:, i1)
      c = cross3(e1, e2)
      a = a + 0.5_R8P * sqrt(dot_product(c, c))
   enddo
   endfunction area

   subroutine append(self, other)
   !< Append all vertices and triangles of `other` into `self`.
   class(isosurface_object), intent(inout) :: self  !< Destination isosurface.
   type(isosurface_object),  intent(in)    :: other !< Source isosurface to append.
   integer(I4P)                            :: nv0, nt0, nv1, nt1, nv, nt !< Counts.
   real(R8P),        allocatable           :: v(:,:), n(:,:), s(:)       !< Merged arrays.
   integer(I4P),     allocatable           :: tri(:,:)                   !< Merged triangles.
   logical                                 :: has_s                      !< Preserve scalars.

   nv1 = other%n_vertices
   nt1 = other%n_triangles
   if (nv1 <= 0_I4P .or. nt1 <= 0_I4P) return
   nv0 = self%n_vertices
   nt0 = self%n_triangles
   if (nv0 <= 0_I4P) then
      if (allocated(other%scalars)) then
         call self%set_mesh(other%vertices(:, 1:nv1), other%triangles(:, 1:nt1), normals=other%normals(:, 1:nv1), &
                            scalars=other%scalars(1:nv1), scalar_name=other%scalar_name)
      else
         call self%set_mesh(other%vertices(:, 1:nv1), other%triangles(:, 1:nt1), normals=other%normals(:, 1:nv1))
      endif
      return
   endif
   nv = nv0 + nv1
   nt = nt0 + nt1
   allocate(v(3, nv), n(3, nv), tri(3, nt))
   v(:, 1:nv0) = self%vertices(:, 1:nv0)
   v(:, nv0 + 1_I4P:nv) = other%vertices(:, 1:nv1)
   n(:, 1:nv0) = self%normals(:, 1:nv0)
   n(:, nv0 + 1_I4P:nv) = other%normals(:, 1:nv1)
   tri(:, 1:nt0) = self%triangles(:, 1:nt0)
   tri(:, nt0 + 1_I4P:nt) = other%triangles(:, 1:nt1) + nv0
   call move_alloc(v, self%vertices)
   call move_alloc(n, self%normals)
   call move_alloc(tri, self%triangles)

   has_s = allocated(self%scalars) .and. allocated(other%scalars)
   if (has_s) then
      allocate(s(nv))
      s(1:nv0) = self%scalars(1:nv0)
      s(nv0 + 1_I4P:nv) = other%scalars(1:nv1)
      call move_alloc(s, self%scalars)
   else
      if (allocated(self%scalars)) deallocate(self%scalars)
      if (allocated(self%scalar_name)) deallocate(self%scalar_name)
   endif
   self%n_vertices = nv
   self%n_triangles = nt
   self%lo = min(self%lo, other%lo)
   self%hi = max(self%hi, other%hi)
   endsubroutine append

   subroutine extract_grid(self, field, lo, spacing, level, color_field, color_name, mask)
   !< Extract a Marching Cubes isosurface `field = level` on a uniform 3D grid `(nx, ny, nz)`.
   !<
   !< Grid point `(i, j, k)` (1-based) sits at `lo + ([i, j, k] - 1) * spacing`.
   !< Optional `color_field(nx, ny, nz)` is linearly interpolated onto every cut vertex.
   !< Optional `mask(nx, ny, nz)` skips any cube having a masked (`.true.`) corner.
   class(isosurface_object), intent(inout)        :: self                 !< Output isosurface.
   real(R8P),                intent(in)           :: field(:,:,:)         !< Scalar field `(nx, ny, nz)`.
   real(R8P),                intent(in)           :: lo(3)                !< Coordinate of point `(1, 1, 1)`.
   real(R8P),                intent(in)           :: spacing(3)           !< Grid spacing `(dx, dy, dz)`.
   real(R8P),                intent(in)           :: level                !< Isosurface threshold.
   real(R8P),                intent(in), optional :: color_field(:,:,:)   !< Secondary scalar `(nx, ny, nz)`.
   character(len=*),         intent(in), optional :: color_name           !< Secondary scalar name.
   logical,                  intent(in), optional :: mask(:,:,:)          !< Optional mask (`.true.` = skip).
   integer(I4P)                                   :: nx, ny, nz           !< Grid dimensions.
   real(R8P), allocatable                         :: gx(:,:,:), gy(:,:,:), gz(:,:,:) !< Grid gradient.
   real(R8P), allocatable                         :: x(:), y(:), z(:)     !< Axis coordinates.
   integer(I4P)                                   :: i, j, k              !< Counters.
   character(len=:), allocatable                  :: cname                !< Color name.
   real(R4P), allocatable                         :: vg(:,:,:), ng(:,:,:), sg(:,:) !< GPU output triangles.
   integer(I4P)                                   :: n_gpu_tris, t_k, v0  !< GPU triangle counters.
   logical                                        :: ran_gpu, has_c       !< GPU dispatch flags.

   call self%free()
   nx = size(field, 1, kind=I4P)
   ny = size(field, 2, kind=I4P)
   nz = size(field, 3, kind=I4P)
   if (nx < 2_I4P .or. ny < 2_I4P .or. nz < 2_I4P) return

   cname = 'scalar'
   if (present(color_name)) then
      if (len_trim(color_name) > 0) cname = trim(color_name)
   endif

   if (gpu_is_available() .and. .not. present(mask) .and. int(nx, I8P) * int(ny, I8P) * int(nz, I8P) >= 16384_I8P) then
      has_c = present(color_field)
      call extract_grid_gpu_mc(field, lo, spacing, level, vg, ng, sg, n_gpu_tris, has_c, color_field, ran_gpu)
      if (ran_gpu) then
         self%n_triangles = n_gpu_tris
         self%n_vertices  = 3_I4P * n_gpu_tris
         allocate(self%vertices(3, self%n_vertices), self%normals(3, self%n_vertices), self%triangles(3, n_gpu_tris))
         if (has_c) then
            allocate(self%scalars(self%n_vertices))
            self%scalar_name = cname
         endif
         do t_k = 1_I4P, n_gpu_tris
            v0 = 3_I4P * (t_k - 1_I4P)
            self%vertices(:, v0 + 1_I4P) = real(vg(:, 1, t_k), R8P)
            self%vertices(:, v0 + 2_I4P) = real(vg(:, 2, t_k), R8P)
            self%vertices(:, v0 + 3_I4P) = real(vg(:, 3, t_k), R8P)
            self%normals(:,  v0 + 1_I4P) = real(ng(:, 1, t_k), R8P)
            self%normals(:,  v0 + 2_I4P) = real(ng(:, 2, t_k), R8P)
            self%normals(:,  v0 + 3_I4P) = real(ng(:, 3, t_k), R8P)
            self%triangles(1, t_k) = v0 + 1_I4P
            self%triangles(2, t_k) = v0 + 2_I4P
            self%triangles(3, t_k) = v0 + 3_I4P
            if (has_c) then
               self%scalars(v0 + 1_I4P) = real(sg(1, t_k), R8P)
               self%scalars(v0 + 2_I4P) = real(sg(2, t_k), R8P)
               self%scalars(v0 + 3_I4P) = real(sg(3, t_k), R8P)
            endif
         enddo
         call self%update_bounds()
         return
      endif
   endif

   allocate(x(nx), y(ny), z(nz))
   do i = 1_I4P, nx
      x(i) = lo(1) + real(i - 1_I4P, R8P) * spacing(1)
   enddo
   do j = 1_I4P, ny
      y(j) = lo(2) + real(j - 1_I4P, R8P) * spacing(2)
   enddo
   do k = 1_I4P, nz
      z(k) = lo(3) + real(k - 1_I4P, R8P) * spacing(3)
   enddo

   call compute_rectilinear_gradient(field, x, y, z, gx, gy, gz)
   cname = 'scalar'
   if (present(color_name)) then
      if (len_trim(color_name) > 0) cname = trim(color_name)
   endif
   call extract_rectilinear_core(self, field, gx, gy, gz, x, y, z, 1_I4P, nx - 1_I4P, 1_I4P, ny - 1_I4P, &
                                 1_I4P, nz - 1_I4P, level, color_field=color_field, color_name=cname, mask=mask)
   endsubroutine extract_grid

   subroutine extract_mesh(self, mesh, expr, level, iostat, iomsg, color_expr, color_name)
   !< Extract a Marching Cubes isosurface `expr = level` across all 3D blocks of `mesh`.
   !<
   !< Supports uniform, rectilinear, curvilinear, and multi-level AMR `mesh_object` datasets.
   !< Evaluates any `foresight_mesh_fields` expression (e.g. `'q_criterion(u,v,w)'`, `'lambda2(u,v,w)'`, `'Mach'`).
   !< Optional `color_expr` evaluates a secondary scalar field (e.g. `'helicity(u,v,w)'`, `'sqrt(u**2+v**2+w**2)'`).
   class(isosurface_object),      intent(inout)        :: self       !< Output isosurface.
   type(mesh_object),             intent(in)           :: mesh       !< Input mesh.
   character(len=*),              intent(in)           :: expr       !< Isosurface field expression.
   real(R8P),                     intent(in)           :: level      !< Isosurface value.
   integer(I4P),                  intent(out)          :: iostat     !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg      !< Error message.
   character(len=*),              intent(in), optional :: color_expr !< Optional secondary scalar expression.
   character(len=*),              intent(in), optional :: color_name !< Name of secondary scalar (default `color_expr`).
   type(field_expression)                              :: f_iso, f_col !< Compiled expressions.
   logical                                             :: has_color  !< Secondary scalar requested.
   character(len=:), allocatable                       :: cname      !< Secondary scalar name.
   integer(I4P)                                        :: nb, b      !< Block count & index.
   real(R8P)                                           :: dom_lo(3), dom_hi(3) !< Global mesh bounds.
   integer(I4P)                                        :: n(3), g1(3), g2(3), c(3) !< Block sizes.
   integer(I4P)                                        :: win(2,3), v_lo(3), layers(2,3) !< Evaluation window.
   integer(I4P)                                        :: c_lo(3), c_layers(2,3) !< Color window.
   integer(I4P)                                        :: i0, i1, j0, j1, k0, k1 !< Cube ranges in window.
   integer(I4P)                                        :: ax, ii, jj, kk, sh(3)  !< Counters.
   real(R8P), allocatable                              :: fv(:,:,:), cv(:,:,:)   !< Window field & color values.
   real(R8P), allocatable                              :: gx(:,:,:), gy(:,:,:), gz(:,:,:) !< Gradients.
   real(R8P), allocatable                              :: xc(:), yc(:), zc(:)    !< 1D coordinates.
   real(R8P), allocatable                              :: pts(:,:,:,:)           !< Curvilinear cell centers.
   type(isosurface_object)                             :: blk_iso                !< Single-block extraction.
   type(isosurface_object), allocatable                :: blk_isos(:)            !< Per-block parallel results.
   integer(I4P), allocatable                           :: blk_ios(:)             !< Per-block status.
   integer(I4P)                                        :: tot_v, tot_t, v_off, t_off, nv_b, nt_b !< Deterministic merge.
   logical                                             :: par_ok, dummy_os       !< Parallel eligibility.

   call self%free()
   iostat = 0_I4P
   iomsg = ''
   if (.not. allocated(mesh%blocks)) then
      call fail('extract_mesh: mesh has no blocks', iostat, iomsg)
      return
   endif
   if (any(mesh%null_axis)) then
      call fail('extract_mesh: 3D isosurface requires a 3D mesh (no null axis)', iostat, iomsg)
      return
   endif
   nb = size(mesh%blocks, kind=I4P)
   if (nb < 1_I4P) then
      call fail('extract_mesh: mesh has no blocks', iostat, iomsg)
      return
   endif

   call f_iso%compile(expr, mesh, iostat, iomsg)
   if (iostat /= 0_I4P) return
   has_color = .false.
   cname = ''
   if (present(color_expr)) then
      if (len_trim(color_expr) > 0) then
         has_color = .true.
         call f_col%compile(color_expr, mesh, iostat, iomsg)
         if (iostat /= 0_I4P) return
         if (present(color_name)) then
            if (len_trim(color_name) > 0) cname = trim(color_name)
         endif
         if (len_trim(cname) == 0) cname = trim(adjustl(color_expr))
      endif
   endif

   call mesh%bounds(dom_lo, dom_hi)

   par_ok = (nb >= 2_I4P) .and. f_iso%is_parallel_safe()
   if (has_color) par_ok = par_ok .and. f_col%is_parallel_safe()

   if (par_ok) then
      allocate(blk_isos(nb), blk_ios(nb))
      blk_ios = 0_I4P
      !$omp parallel do default(none) &
      !$omp shared(nb, mesh, dom_hi, f_iso, f_col, has_color, level, blk_isos, blk_ios) &
      !$omp private(b, n, c, g1, g2, ax, win, fv, v_lo, layers, cv, c_lo, c_layers, sh, &
      !$omp         i0, i1, j0, j1, k0, k1, ii, jj, kk, pts, xc, yc, zc, gx, gy, gz, dummy_os) &
      !$omp schedule(dynamic, 1)
      do b = 1_I4P, nb
         n = mesh%blocks(b)%stored()
         c = mesh%blocks(b)%cells
         g1 = mesh%blocks(b)%ghosts(1, :)
         g2 = mesh%blocks(b)%ghosts(2, :)
         if (any(c < 2_I4P)) cycle
         do ax = 1_I4P, 3_I4P
            win(1, ax) = max(1_I4P, g1(ax) + 1_I4P - min(g1(ax), 1_I4P))
            win(2, ax) = min(n(ax), g1(ax) + c(ax) + min(g2(ax), 1_I4P))
         enddo
         call f_iso%on_block_window_numeric(mesh, b, win, fv, v_lo, layers, blk_ios(b), dummy_os)
         if (blk_ios(b) /= 0_I4P) cycle
         if (has_color) then
            call f_col%on_block_window_numeric(mesh, b, win, cv, c_lo, c_layers, blk_ios(b), dummy_os)
            if (blk_ios(b) /= 0_I4P) cycle
         endif
         if (minval(fv) >= level .or. maxval(fv) < level) cycle

         sh = shape(fv, kind=I4P)
         i0 = (g1(1) + 1_I4P) - v_lo(1) + 1_I4P
         j0 = (g1(2) + 1_I4P) - v_lo(2) + 1_I4P
         k0 = (g1(3) + 1_I4P) - v_lo(3) + 1_I4P
         i1 = (g1(1) + c(1) - 1_I4P) - v_lo(1) + 1_I4P
         j1 = (g1(2) + c(2) - 1_I4P) - v_lo(2) + 1_I4P
         k1 = (g1(3) + c(3) - 1_I4P) - v_lo(3) + 1_I4P
         if (g2(1) >= 1_I4P .and. mesh%blocks(b)%hi(1) < dom_hi(1) - 0.5_R8P * mesh%blocks(b)%spacing(1) .and. &
             i1 + 1_I4P < sh(1)) i1 = i1 + 1_I4P
         if (g2(2) >= 1_I4P .and. mesh%blocks(b)%hi(2) < dom_hi(2) - 0.5_R8P * mesh%blocks(b)%spacing(2) .and. &
             j1 + 1_I4P < sh(2)) j1 = j1 + 1_I4P
         if (g2(3) >= 1_I4P .and. mesh%blocks(b)%hi(3) < dom_hi(3) - 0.5_R8P * mesh%blocks(b)%spacing(3) .and. &
             k1 + 1_I4P < sh(3)) k1 = k1 + 1_I4P
         i0 = max(1_I4P, i0) ; i1 = min(sh(1) - 1_I4P, i1)
         j0 = max(1_I4P, j0) ; j1 = min(sh(2) - 1_I4P, j1)
         k0 = max(1_I4P, k0) ; k1 = min(sh(3) - 1_I4P, k1)
         if (i1 < i0 .or. j1 < j0 .or. k1 < k0) cycle

         if (mesh%blocks(b)%kind == BLOCK_CURVILINEAR .and. allocated(mesh%blocks(b)%xyz)) then
            allocate(pts(3, sh(1), sh(2), sh(3)))
            do kk = 1_I4P, sh(3)
               do jj = 1_I4P, sh(2)
                  do ii = 1_I4P, sh(1)
                     pts(:, ii, jj, kk) = mesh%blocks(b)%cell_center(v_lo(1) + ii - 1_I4P, &
                                                                     v_lo(2) + jj - 1_I4P, &
                                                                     v_lo(3) + kk - 1_I4P)
                  enddo
               enddo
            enddo
            call compute_curvilinear_gradient(fv, pts, gx, gy, gz)
            if (has_color) then
               call extract_curvilinear_core(blk_isos(b), fv, gx, gy, gz, pts, i0, i1, j0, j1, k0, k1, level, &
                                             color_field=cv)
            else
               call extract_curvilinear_core(blk_isos(b), fv, gx, gy, gz, pts, i0, i1, j0, j1, k0, k1, level)
            endif
            deallocate(pts)
         else
            allocate(xc(sh(1)), yc(sh(2)), zc(sh(3)))
            do ii = 1_I4P, sh(1)
               xc(ii) = mesh%blocks(b)%center(1_I4P, v_lo(1) + ii - 1_I4P)
            enddo
            do jj = 1_I4P, sh(2)
               yc(jj) = mesh%blocks(b)%center(2_I4P, v_lo(2) + jj - 1_I4P)
            enddo
            do kk = 1_I4P, sh(3)
               zc(kk) = mesh%blocks(b)%center(3_I4P, v_lo(3) + kk - 1_I4P)
            enddo
            call compute_rectilinear_gradient(fv, xc, yc, zc, gx, gy, gz)
            if (has_color) then
               call extract_rectilinear_core(blk_isos(b), fv, gx, gy, gz, xc, yc, zc, i0, i1, j0, j1, k0, k1, level, &
                                             color_field=cv)
            else
               call extract_rectilinear_core(blk_isos(b), fv, gx, gy, gz, xc, yc, zc, i0, i1, j0, j1, k0, k1, level)
            endif
            deallocate(xc, yc, zc)
         endif
         if (allocated(fv)) deallocate(fv)
         if (allocated(cv)) deallocate(cv)
         if (allocated(gx)) deallocate(gx)
         if (allocated(gy)) deallocate(gy)
         if (allocated(gz)) deallocate(gz)
      enddo
      !$omp end parallel do

      ! Check errors and merge deterministically in ascending block order `1..nb`
      tot_v = 0_I4P ; tot_t = 0_I4P
      do b = 1_I4P, nb
         if (blk_ios(b) /= 0_I4P) then
            call fail('extract_mesh: required field missing on block', iostat, iomsg)
            return
         endif
         tot_v = tot_v + blk_isos(b)%n_vertices
         tot_t = tot_t + blk_isos(b)%n_triangles
      enddo
      if (tot_v > 0_I4P .and. tot_t > 0_I4P) then
         self%n_vertices = tot_v
         self%n_triangles = tot_t
         allocate(self%vertices(3, tot_v), self%normals(3, tot_v), self%triangles(3, tot_t))
         if (has_color) then
            allocate(self%scalars(tot_v))
            self%scalar_name = trim(cname)
         endif
         v_off = 0_I4P ; t_off = 0_I4P
         do b = 1_I4P, nb
            nv_b = blk_isos(b)%n_vertices ; nt_b = blk_isos(b)%n_triangles
            if (nv_b <= 0_I4P .or. nt_b <= 0_I4P) cycle
            self%vertices(:, v_off + 1_I4P:v_off + nv_b) = blk_isos(b)%vertices(:, 1:nv_b)
            self%normals(:,  v_off + 1_I4P:v_off + nv_b) = blk_isos(b)%normals(:,  1:nv_b)
            self%triangles(:, t_off + 1_I4P:t_off + nt_b) = blk_isos(b)%triangles(:, 1:nt_b) + v_off
            if (has_color) self%scalars(v_off + 1_I4P:v_off + nv_b) = blk_isos(b)%scalars(1:nv_b)
            v_off = v_off + nv_b ; t_off = t_off + nt_b
         enddo
         call self%update_bounds()
      endif
      return
   endif

   do b = 1_I4P, nb
      n = mesh%blocks(b)%stored()
      c = mesh%blocks(b)%cells
      g1 = mesh%blocks(b)%ghosts(1, :)
      g2 = mesh%blocks(b)%ghosts(2, :)
      if (any(c < 2_I4P)) cycle

      ! Request interior plus up to 1 ghost layer on each side for smooth boundary gradients and inter-block seams
      do ax = 1_I4P, 3_I4P
         win(1, ax) = max(1_I4P, g1(ax) + 1_I4P - min(g1(ax), 1_I4P))
         win(2, ax) = min(n(ax), g1(ax) + c(ax) + min(g2(ax), 1_I4P))
      enddo

      call f_iso%on_block_window(mesh, b, win, fv, v_lo, layers, iostat, iomsg)
      if (iostat /= 0_I4P) return
      if (has_color) then
         call f_col%on_block_window(mesh, b, win, cv, c_lo, c_layers, iostat, iomsg)
         if (iostat /= 0_I4P) return
      endif

      ! Quick block reject: skip if all values strictly above or strictly below level
      if (minval(fv) >= level .or. maxval(fv) < level) cycle

      sh = shape(fv, kind=I4P)
      ! Cube range inside `fv`: interior cell centers `[g1+1 .. g1+c-1]`, plus high seam cell if an internal
      ! multi-block face with valid high ghost exists (eliminates gaps without duplicating faces).
      i0 = (g1(1) + 1_I4P) - v_lo(1) + 1_I4P
      j0 = (g1(2) + 1_I4P) - v_lo(2) + 1_I4P
      k0 = (g1(3) + 1_I4P) - v_lo(3) + 1_I4P
      i1 = (g1(1) + c(1) - 1_I4P) - v_lo(1) + 1_I4P
      j1 = (g1(2) + c(2) - 1_I4P) - v_lo(2) + 1_I4P
      k1 = (g1(3) + c(3) - 1_I4P) - v_lo(3) + 1_I4P
      if (nb > 1_I4P) then
         if (g2(1) >= 1_I4P .and. mesh%blocks(b)%hi(1) < dom_hi(1) - 0.5_R8P * mesh%blocks(b)%spacing(1) .and. &
             i1 + 1_I4P < sh(1)) i1 = i1 + 1_I4P
         if (g2(2) >= 1_I4P .and. mesh%blocks(b)%hi(2) < dom_hi(2) - 0.5_R8P * mesh%blocks(b)%spacing(2) .and. &
             j1 + 1_I4P < sh(2)) j1 = j1 + 1_I4P
         if (g2(3) >= 1_I4P .and. mesh%blocks(b)%hi(3) < dom_hi(3) - 0.5_R8P * mesh%blocks(b)%spacing(3) .and. &
             k1 + 1_I4P < sh(3)) k1 = k1 + 1_I4P
      endif
      i0 = max(1_I4P, i0) ; i1 = min(sh(1) - 1_I4P, i1)
      j0 = max(1_I4P, j0) ; j1 = min(sh(2) - 1_I4P, j1)
      k0 = max(1_I4P, k0) ; k1 = min(sh(3) - 1_I4P, k1)
      if (i1 < i0 .or. j1 < j0 .or. k1 < k0) cycle

      if (mesh%blocks(b)%kind == BLOCK_CURVILINEAR .and. allocated(mesh%blocks(b)%xyz)) then
         allocate(pts(3, sh(1), sh(2), sh(3)))
         do kk = 1_I4P, sh(3)
            do jj = 1_I4P, sh(2)
               do ii = 1_I4P, sh(1)
                  pts(:, ii, jj, kk) = mesh%blocks(b)%cell_center(v_lo(1) + ii - 1_I4P, &
                                                                  v_lo(2) + jj - 1_I4P, &
                                                                  v_lo(3) + kk - 1_I4P)
               enddo
            enddo
         enddo
         call compute_curvilinear_gradient(fv, pts, gx, gy, gz)
         if (has_color) then
            call extract_curvilinear_core(blk_iso, fv, gx, gy, gz, pts, i0, i1, j0, j1, k0, k1, level, &
                                          color_field=cv, color_name=cname)
         else
            call extract_curvilinear_core(blk_iso, fv, gx, gy, gz, pts, i0, i1, j0, j1, k0, k1, level)
         endif
         deallocate(pts)
      else
         allocate(xc(sh(1)), yc(sh(2)), zc(sh(3)))
         do ii = 1_I4P, sh(1)
            xc(ii) = mesh%blocks(b)%center(1_I4P, v_lo(1) + ii - 1_I4P)
         enddo
         do jj = 1_I4P, sh(2)
            yc(jj) = mesh%blocks(b)%center(2_I4P, v_lo(2) + jj - 1_I4P)
         enddo
         do kk = 1_I4P, sh(3)
            zc(kk) = mesh%blocks(b)%center(3_I4P, v_lo(3) + kk - 1_I4P)
         enddo
         call compute_rectilinear_gradient(fv, xc, yc, zc, gx, gy, gz)
         if (has_color) then
            call extract_rectilinear_core(blk_iso, fv, gx, gy, gz, xc, yc, zc, i0, i1, j0, j1, k0, k1, level, &
                                          color_field=cv, color_name=cname)
         else
            call extract_rectilinear_core(blk_iso, fv, gx, gy, gz, xc, yc, zc, i0, i1, j0, j1, k0, k1, level)
         endif
         deallocate(xc, yc, zc)
      endif
      call self%append(blk_iso)
   enddo
   endsubroutine extract_mesh

   subroutine write_vtp(self, file, iostat, iomsg, format)
   !< Export `self` to VTK XML PolyData (`.vtp`) or VTKHDF PolyData (`.vtkhdf`) via `VTKFortran`.
   class(isosurface_object),      intent(in)           :: self   !< Isosurface.
   character(len=*),              intent(in)           :: file   !< Output path (`.vtp` or `.vtkhdf`).
   integer(I4P),                  intent(out)          :: iostat !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg  !< Error message.
   character(len=*),              intent(in), optional :: format !< Encoding: `'binary'` (default), `'ascii'`, `'vtkhdf'`.
   type(vtk_file)                                      :: vtk    !< VTKFortran writer.
   character(len=:), allocatable                       :: fmt, ext !< Format & extension.
   real(R8P),        allocatable                       :: x(:), y(:), z(:) !< Vertex coordinates.
   integer(I4P),     allocatable                       :: conn(:), offs(:) !< 0-based connectivity & offsets.
   integer(I4P)                                        :: err, nv, nt, t   !< Error, counts, index.
   character(len=:), allocatable                       :: sname            !< Scalar array name.

   iostat = 0_I4P
   iomsg = ''
   nv = self%n_vertices
   nt = self%n_triangles
   if (nv < 1_I4P .or. nt < 1_I4P) then
      call fail(trim(file)//': cannot write empty isosurface', iostat, iomsg)
      return
   endif

   ext = lower_ext(file)
   if (ext == '.vtkhdf') then
      fmt = 'vtkhdf'
   else
      fmt = 'binary'
      if (present(format)) then
         if (len_trim(format) > 0) fmt = trim(adjustl(format))
      endif
   endif

   allocate(x(nv), y(nv), z(nv), conn(3_I4P * nt), offs(nt))
   x = self%vertices(1, 1:nv)
   y = self%vertices(2, 1:nv)
   z = self%vertices(3, 1:nv)
   do t = 1_I4P, nt
      conn(3_I4P * t - 2_I4P) = self%triangles(1, t) - 1_I4P
      conn(3_I4P * t - 1_I4P) = self%triangles(2, t) - 1_I4P
      conn(3_I4P * t)         = self%triangles(3, t) - 1_I4P
      offs(t)                 = 3_I4P * t
   enddo

   err = vtk%initialize(format=fmt, filename=trim(file), mesh_topology='PolyData')
   if (err /= 0_I4P) then
      call fail(trim(file)//': VTKFortran initialize failed', iostat, iomsg)
      return
   endif
   err = vtk%xml_writer%write_piece(np=nv, nverts=0_I4P, nlines=0_I4P, nstrips=0_I4P, npolys=nt)
   if (err == 0_I4P) err = vtk%xml_writer%write_geo(np=nv, nc=nt, x=x, y=y, z=z)
   if (err == 0_I4P) err = vtk%xml_writer%write_polydata_cells(polys_connectivity=conn, polys_offset=offs)
   if (err == 0_I4P) then
      if (allocated(self%scalars)) then
         sname = 'scalar'
         if (allocated(self%scalar_name)) then
            if (len_trim(self%scalar_name) > 0) sname = trim(self%scalar_name)
         endif
         err = vtk%xml_writer%write_dataarray(location='node', action='open', scalars=sname, normals='Normals')
         if (err == 0_I4P) err = vtk%xml_writer%write_dataarray(data_name='Normals', x=self%normals(:, 1:nv))
         if (err == 0_I4P) err = vtk%xml_writer%write_dataarray(data_name=sname, x=self%scalars(1:nv))
         if (err == 0_I4P) err = vtk%xml_writer%write_dataarray(location='node', action='close')
      else
         err = vtk%xml_writer%write_dataarray(location='node', action='open', normals='Normals')
         if (err == 0_I4P) err = vtk%xml_writer%write_dataarray(data_name='Normals', x=self%normals(:, 1:nv))
         if (err == 0_I4P) err = vtk%xml_writer%write_dataarray(location='node', action='close')
      endif
   endif
   if (err == 0_I4P) err = vtk%xml_writer%write_piece()
   err = max(abs(err), abs(vtk%finalize()))
   if (err /= 0_I4P) call fail(trim(file)//': VTKFortran PolyData write failed', iostat, iomsg)
   endsubroutine write_vtp

   subroutine read_vtp(self, file, iostat, iomsg)
   !< Read a VTK XML PolyData (`.vtp`) or VTKHDF PolyData (`.vtkhdf`) file into `self` via `VTKFortran`.
   class(isosurface_object),      intent(inout) :: self   !< Output isosurface.
   character(len=*),              intent(in)    :: file   !< Input path.
   integer(I4P),                  intent(out)   :: iostat !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg  !< Error message.
   type(vtk_file)                               :: vtk    !< VTKFortran reader.
   logical                                      :: exists !< File exists.
   integer(I4P)                                 :: err, nv, npolys, nt, p, k, i0, i1, m, nc !< Counters.
   integer(I8P)                                 :: ntu                 !< Tuple count.
   real(R8P),        allocatable                :: rx(:), ry(:), rz(:) !< Read vertex coords.
   integer(I4P),     allocatable                :: conn(:), offs(:)    !< Read poly connectivity & offsets.
   real(R8P),        allocatable                :: verts(:,:), norms(:,:), s1d(:), v2d(:,:) !< Mesh buffers.
   integer(I4P),     allocatable                :: tris(:,:)           !< Triangles.
   character(len=:), allocatable                :: names(:), sname     !< PointData array names.
   logical                                      :: has_norms, has_scal !< Found attributes.

   call self%free()
   iostat = 0_I4P
   iomsg = ''
   inquire(file=trim(file), exist=exists)
   if (.not. exists) then
      call fail(trim(file)//': no such file', iostat, iomsg)
      return
   endif

   err = vtk%initialize(filename=trim(file), action='read')
   if (err /= 0_I4P) then
      call fail(trim(file)//': cannot open VTK PolyData file', iostat, iomsg)
      return
   endif

   err = vtk%xml_reader%read_geo(x=rx, y=ry, z=rz)
   if (err /= 0_I4P .or. .not. allocated(rx)) then
      err = vtk%finalize()
      call fail(trim(file)//': cannot read PolyData points', iostat, iomsg)
      return
   endif
   nv = size(rx, kind=I4P)

   err = vtk%xml_reader%read_polydata_cells(block='polys', connectivity=conn, offset=offs)
   if (err /= 0_I4P .or. .not. allocated(offs)) then
      err = vtk%finalize()
      call fail(trim(file)//': cannot read PolyData polygons', iostat, iomsg)
      return
   endif
   npolys = size(offs, kind=I4P)

   ! Count triangles (fan-triangulating any polygon with >3 vertices)
   nt = 0_I4P
   i0 = 1_I4P
   do p = 1_I4P, npolys
      i1 = offs(p)
      m = i1 - i0 + 1_I4P
      if (m >= 3_I4P) nt = nt + (m - 2_I4P)
      i0 = i1 + 1_I4P
   enddo

   allocate(verts(3, nv), tris(3, nt))
   verts(1, :) = rx(1:nv)
   verts(2, :) = ry(1:nv)
   verts(3, :) = rz(1:nv)

   k = 0_I4P
   i0 = 1_I4P
   do p = 1_I4P, npolys
      i1 = offs(p)
      m = i1 - i0 + 1_I4P
      if (m >= 3_I4P) then
         do nc = 1_I4P, m - 2_I4P
            k = k + 1_I4P
            tris(1, k) = conn(i0) + 1_I4P
            tris(2, k) = conn(i0 + nc) + 1_I4P
            tris(3, k) = conn(i0 + nc + 1_I4P) + 1_I4P
         enddo
      endif
      i0 = i1 + 1_I4P
   enddo

   ! Read optional Normals and first scalar point-data array
   has_norms = .false.
   has_scal = .false.
   sname = ''
   err = vtk%xml_reader%get_dataarray_names(location='node', names=names)
   if (err == 0_I4P .and. allocated(names)) then
      do k = 1_I4P, size(names, kind=I4P)
         err = vtk%xml_reader%get_dataarray_info(location='node', data_name=trim(names(k)), n_components=nc, n_tuples=ntu)
         if (err /= 0_I4P) cycle
         if (.not. has_norms .and. nc == 3_I4P .and. (trim(names(k)) == 'Normals' .or. trim(names(k)) == 'normals')) then
            err = vtk%xml_reader%read_dataarray(location='node', data_name=trim(names(k)), x=v2d)
            if (err == 0_I4P .and. allocated(v2d)) then
               if (size(v2d, 1, kind=I4P) == 3_I4P .and. size(v2d, 2, kind=I4P) >= nv) then
                  allocate(norms(3, nv))
                  norms = v2d(:, 1:nv)
                  has_norms = .true.
               endif
            endif
         elseif (.not. has_scal .and. nc == 1_I4P) then
            err = vtk%xml_reader%read_dataarray(location='node', data_name=trim(names(k)), x=s1d)
            if (err == 0_I4P .and. allocated(s1d)) then
               if (size(s1d, kind=I4P) >= nv) then
                  sname = trim(names(k))
                  has_scal = .true.
               endif
            endif
         endif
      enddo
   endif
   err = vtk%finalize()

   if (has_norms .and. has_scal) then
      call self%set_mesh(verts, tris, normals=norms, scalars=s1d(1:nv), scalar_name=sname)
   elseif (has_norms) then
      call self%set_mesh(verts, tris, normals=norms)
   elseif (has_scal) then
      call self%set_mesh(verts, tris, scalars=s1d(1:nv), scalar_name=sname)
   else
      call self%set_mesh(verts, tris)
   endif
   endsubroutine read_vtp

   subroutine to_surface(self, surf, iostat, iomsg)
   !< Convert `self` into a `surface_object` (with AABB BVH built for distance/occlusion queries).
   class(isosurface_object),      intent(in)    :: self   !< Isosurface.
   type(surface_object),          intent(inout) :: surf   !< Output surface object.
   integer(I4P),                  intent(out)   :: iostat !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg  !< Error message.
   real(R8P), allocatable                       :: tv(:,:,:) !< Unindexed triangle vertices `(3, 3, nt)`.
   integer(I4P)                                 :: t      !< Counter.

   iostat = 0_I4P
   iomsg = ''
   if (self%n_triangles < 1_I4P) then
      call surf%free()
      return
   endif
   allocate(tv(3, 3, self%n_triangles))
   do t = 1_I4P, self%n_triangles
      tv(:, 1, t) = self%vertices(:, self%triangles(1, t))
      tv(:, 2, t) = self%vertices(:, self%triangles(2, t))
      tv(:, 3, t) = self%vertices(:, self%triangles(3, t))
   enddo
   call surf%set_triangles(tv, iostat, iomsg)
   endsubroutine to_surface

   !--- Core Marching Cubes with O(N^2) slab edge deduplication --------------------------------------------------------

   subroutine extract_rectilinear_core(iso, field, gx, gy, gz, x, y, z, i0, i1, j0, j1, k0, k1, level, &
                                       color_field, color_name, mask)
   !< Core Marching Cubes on a rectilinear grid over cube index box `[i0..i1, j0..j1, k0..k1]`.
   type(isosurface_object), intent(inout)        :: iso               !< Output isosurface.
   real(R8P),               intent(in)           :: field(:,:,:)      !< Scalar field.
   real(R8P),               intent(in)           :: gx(:,:,:), gy(:,:,:), gz(:,:,:) !< Field gradient.
   real(R8P),               intent(in)           :: x(:), y(:), z(:)  !< Grid coordinates.
   integer(I4P),            intent(in)           :: i0, i1, j0, j1, k0, k1 !< Inclusive cube range.
   real(R8P),               intent(in)           :: level             !< Threshold.
   real(R8P),               intent(in), optional :: color_field(:,:,:) !< Optional secondary scalar.
   character(len=*),        intent(in), optional :: color_name        !< Secondary scalar name.
   logical,                 intent(in), optional :: mask(:,:,:)       !< Optional mask.
   integer(I4P)                                  :: nx, ny            !< Grid sizes.
   integer(I4P), allocatable                     :: ex(:,:,:), ey(:,:,:), ez(:,:) !< 2-slab edge vertex indices.
   real(R8P),    allocatable                     :: vb(:,:), nb(:,:), sb(:)       !< Dynamic vertex/normal/scalar buffers.
   integer(I4P), allocatable                     :: tb(:,:)           !< Dynamic triangle buffer.
   integer(I4P)                                  :: nv, nt, vcap, tcap !< Counts & capacities.
   integer(I4P)                                  :: cur, nxt, tmp     !< Slab indices (1 or 2).
   integer(I4P)                                  :: i, j, k, c, e, it, flags, edges !< Loop variables.
   integer(I4P)                                  :: ia, ja, ka, ib, jb, kb !< Edge endpoint grid indices.
   integer(I4P)                                  :: ev(0:11), row(13), i1v, i2v, i3v, vid !< Edge vertices & tri.
   real(R8P)                                     :: corner(0:7), fa, fb, denom, tpar !< Corner & interp values.
   real(R8P)                                     :: p(3), gn(3), gnorm, sc, e1(3), e2(3), fn(3), navg(3) !< Geometry.
   logical                                       :: has_col, has_mask, skip_cube !< Flags.

   call iso%free()
   nx = size(field, 1, kind=I4P)
   ny = size(field, 2, kind=I4P)
   has_col = present(color_field)
   has_mask = present(mask)

   vcap = 1024_I4P
   tcap = 2048_I4P
   nv = 0_I4P
   nt = 0_I4P
   allocate(vb(3, vcap), nb(3, vcap), tb(3, tcap))
   if (has_col) then
      allocate(sb(vcap))
   else
      allocate(sb(0))
   endif

   allocate(ex(nx - 1_I4P, ny, 2), ey(nx, ny - 1_I4P, 2), ez(nx, ny))
   ex = 0_I4P
   ey = 0_I4P
   cur = 1_I4P
   nxt = 2_I4P

   do k = k0, k1
      ex(:, :, nxt) = 0_I4P
      ey(:, :, nxt) = 0_I4P
      ez = 0_I4P
      do j = j0, j1
         do i = i0, i1
            flags = 0_I4P
            skip_cube = .false.
            do c = 0_I4P, 7_I4P
               ia = i + VERTEX_OFFSET(1, c)
               ja = j + VERTEX_OFFSET(2, c)
               ka = k + VERTEX_OFFSET(3, c)
               if (has_mask) then
                  if (mask(ia, ja, ka)) then
                     skip_cube = .true.
                     exit
                  endif
               endif
               corner(c) = field(ia, ja, ka)
               if (.not. ieee_is_finite(corner(c))) then
                  skip_cube = .true.
                  exit
               endif
               if (corner(c) < level) flags = ior(flags, ishft(1_I4P, c))
            enddo
            if (skip_cube) cycle
            edges = CUBE_EDGE_FLAGS(flags + 1_I4P)
            if (edges == 0_I4P) cycle

            do e = 0_I4P, 11_I4P
               if (iand(edges, ishft(1_I4P, e)) == 0_I4P) cycle
               vid = lookup_edge(e, i, j, cur, nxt, ex, ey, ez)
               if (vid == 0_I4P) then
                  ia = i + VERTEX_OFFSET(1, MC_EDGE(1, e))
                  ja = j + VERTEX_OFFSET(2, MC_EDGE(1, e))
                  ka = k + VERTEX_OFFSET(3, MC_EDGE(1, e))
                  ib = i + VERTEX_OFFSET(1, MC_EDGE(2, e))
                  jb = j + VERTEX_OFFSET(2, MC_EDGE(2, e))
                  kb = k + VERTEX_OFFSET(3, MC_EDGE(2, e))
                  fa = corner(MC_EDGE(1, e))
                  fb = corner(MC_EDGE(2, e))
                  denom = fb - fa
                  if (abs(denom) <= 1.0e-30_R8P) then
                     tpar = 0.5_R8P
                  else
                     tpar = min(1.0_R8P, max(0.0_R8P, (level - fa) / denom))
                  endif
                  p(1) = x(ia) + tpar * (x(ib) - x(ia))
                  p(2) = y(ja) + tpar * (y(jb) - y(ja))
                  p(3) = z(ka) + tpar * (z(kb) - z(ka))
                  ! Outward normal from high-value region (f > level): -grad(f) / |grad(f)|
                  gn(1) = -(gx(ia, ja, ka) + tpar * (gx(ib, jb, kb) - gx(ia, ja, ka)))
                  gn(2) = -(gy(ia, ja, ka) + tpar * (gy(ib, jb, kb) - gy(ia, ja, ka)))
                  gn(3) = -(gz(ia, ja, ka) + tpar * (gz(ib, jb, kb) - gz(ia, ja, ka)))
                  gnorm = sqrt(dot_product(gn, gn))
                  if (gnorm > 1.0e-30_R8P) then
                     gn = gn / gnorm
                  else
                     gn = 0.0_R8P
                  endif
                  sc = 0.0_R8P
                  if (has_col) sc = color_field(ia, ja, ka) + tpar * (color_field(ib, jb, kb) - color_field(ia, ja, ka))
                  call push_vertex(vb, nb, sb, has_col, nv, vcap, p, gn, sc, vid)
                  call store_edge(e, i, j, cur, nxt, ex, ey, ez, vid)
               endif
               ev(e) = vid
            enddo

            row = TRIANGLE_TABLE(:, flags + 1_I4P)
            do it = 0_I4P, 3_I4P
               if (row(3_I4P * it + 1_I4P) < 0_I4P) exit
               i1v = ev(row(3_I4P * it + 1_I4P))
               i2v = ev(row(3_I4P * it + 2_I4P))
               i3v = ev(row(3_I4P * it + 3_I4P))
               if (i1v == i2v .or. i2v == i3v .or. i3v == i1v) cycle
               e1 = vb(:, i2v) - vb(:, i1v)
               e2 = vb(:, i3v) - vb(:, i1v)
               fn = cross3(e1, e2)
               if (dot_product(fn, fn) <= 1.0e-36_R8P) cycle
               navg = nb(:, i1v) + nb(:, i2v) + nb(:, i3v)
               if (dot_product(fn, navg) < 0.0_R8P) then
                  call push_triangle(tb, nt, tcap, i1v, i3v, i2v)
               else
                  call push_triangle(tb, nt, tcap, i1v, i2v, i3v)
               endif
            enddo
         enddo
      enddo
      tmp = cur ; cur = nxt ; nxt = tmp
   enddo

   call finalize_extracted(iso, vb, nb, sb, tb, nv, nt, has_col, color_name)
   endsubroutine extract_rectilinear_core

   subroutine extract_curvilinear_core(iso, field, gx, gy, gz, pts, i0, i1, j0, j1, k0, k1, level, &
                                       color_field, color_name)
   !< Core Marching Cubes on a curvilinear grid with physical cell-center positions `pts(3, nx, ny, nz)`.
   type(isosurface_object), intent(inout)        :: iso               !< Output isosurface.
   real(R8P),               intent(in)           :: field(:,:,:)      !< Scalar field.
   real(R8P),               intent(in)           :: gx(:,:,:), gy(:,:,:), gz(:,:,:) !< Physical gradient.
   real(R8P),               intent(in)           :: pts(:,:,:,:)      !< Point positions `(3, nx, ny, nz)`.
   integer(I4P),            intent(in)           :: i0, i1, j0, j1, k0, k1 !< Inclusive cube range.
   real(R8P),               intent(in)           :: level             !< Threshold.
   real(R8P),               intent(in), optional :: color_field(:,:,:) !< Optional secondary scalar.
   character(len=*),        intent(in), optional :: color_name        !< Secondary scalar name.
   integer(I4P)                                  :: nx, ny            !< Grid sizes.
   integer(I4P), allocatable                     :: ex(:,:,:), ey(:,:,:), ez(:,:) !< 2-slab edge vertex indices.
   real(R8P),    allocatable                     :: vb(:,:), nb(:,:), sb(:)       !< Dynamic buffers.
   integer(I4P), allocatable                     :: tb(:,:)           !< Triangle buffer.
   integer(I4P)                                  :: nv, nt, vcap, tcap !< Counts & capacities.
   integer(I4P)                                  :: cur, nxt, tmp     !< Slab indices.
   integer(I4P)                                  :: i, j, k, c, e, it, flags, edges !< Counters.
   integer(I4P)                                  :: ia, ja, ka, ib, jb, kb !< Endpoints.
   integer(I4P)                                  :: ev(0:11), row(13), i1v, i2v, i3v, vid !< Vertices.
   real(R8P)                                     :: corner(0:7), fa, fb, denom, tpar !< Values.
   real(R8P)                                     :: p(3), gn(3), gnorm, sc, e1(3), e2(3), fn(3), navg(3) !< Geometry.
   logical                                       :: has_col, skip_cube !< Flags.

   call iso%free()
   nx = size(field, 1, kind=I4P)
   ny = size(field, 2, kind=I4P)
   has_col = present(color_field)

   vcap = 1024_I4P
   tcap = 2048_I4P
   nv = 0_I4P
   nt = 0_I4P
   allocate(vb(3, vcap), nb(3, vcap), tb(3, tcap))
   if (has_col) then
      allocate(sb(vcap))
   else
      allocate(sb(0))
   endif

   allocate(ex(nx - 1_I4P, ny, 2), ey(nx, ny - 1_I4P, 2), ez(nx, ny))
   ex = 0_I4P
   ey = 0_I4P
   cur = 1_I4P
   nxt = 2_I4P

   do k = k0, k1
      ex(:, :, nxt) = 0_I4P
      ey(:, :, nxt) = 0_I4P
      ez = 0_I4P
      do j = j0, j1
         do i = i0, i1
            flags = 0_I4P
            skip_cube = .false.
            do c = 0_I4P, 7_I4P
               ia = i + VERTEX_OFFSET(1, c)
               ja = j + VERTEX_OFFSET(2, c)
               ka = k + VERTEX_OFFSET(3, c)
               corner(c) = field(ia, ja, ka)
               if (.not. ieee_is_finite(corner(c))) then
                  skip_cube = .true.
                  exit
               endif
               if (corner(c) < level) flags = ior(flags, ishft(1_I4P, c))
            enddo
            if (skip_cube) cycle
            edges = CUBE_EDGE_FLAGS(flags + 1_I4P)
            if (edges == 0_I4P) cycle

            do e = 0_I4P, 11_I4P
               if (iand(edges, ishft(1_I4P, e)) == 0_I4P) cycle
               vid = lookup_edge(e, i, j, cur, nxt, ex, ey, ez)
               if (vid == 0_I4P) then
                  ia = i + VERTEX_OFFSET(1, MC_EDGE(1, e))
                  ja = j + VERTEX_OFFSET(2, MC_EDGE(1, e))
                  ka = k + VERTEX_OFFSET(3, MC_EDGE(1, e))
                  ib = i + VERTEX_OFFSET(1, MC_EDGE(2, e))
                  jb = j + VERTEX_OFFSET(2, MC_EDGE(2, e))
                  kb = k + VERTEX_OFFSET(3, MC_EDGE(2, e))
                  fa = corner(MC_EDGE(1, e))
                  fb = corner(MC_EDGE(2, e))
                  denom = fb - fa
                  if (abs(denom) <= 1.0e-30_R8P) then
                     tpar = 0.5_R8P
                  else
                     tpar = min(1.0_R8P, max(0.0_R8P, (level - fa) / denom))
                  endif
                  p = pts(:, ia, ja, ka) + tpar * (pts(:, ib, jb, kb) - pts(:, ia, ja, ka))
                  gn(1) = -(gx(ia, ja, ka) + tpar * (gx(ib, jb, kb) - gx(ia, ja, ka)))
                  gn(2) = -(gy(ia, ja, ka) + tpar * (gy(ib, jb, kb) - gy(ia, ja, ka)))
                  gn(3) = -(gz(ia, ja, ka) + tpar * (gz(ib, jb, kb) - gz(ia, ja, ka)))
                  gnorm = sqrt(dot_product(gn, gn))
                  if (gnorm > 1.0e-30_R8P) then
                     gn = gn / gnorm
                  else
                     gn = 0.0_R8P
                  endif
                  sc = 0.0_R8P
                  if (has_col) sc = color_field(ia, ja, ka) + tpar * (color_field(ib, jb, kb) - color_field(ia, ja, ka))
                  call push_vertex(vb, nb, sb, has_col, nv, vcap, p, gn, sc, vid)
                  call store_edge(e, i, j, cur, nxt, ex, ey, ez, vid)
               endif
               ev(e) = vid
            enddo

            row = TRIANGLE_TABLE(:, flags + 1_I4P)
            do it = 0_I4P, 3_I4P
               if (row(3_I4P * it + 1_I4P) < 0_I4P) exit
               i1v = ev(row(3_I4P * it + 1_I4P))
               i2v = ev(row(3_I4P * it + 2_I4P))
               i3v = ev(row(3_I4P * it + 3_I4P))
               if (i1v == i2v .or. i2v == i3v .or. i3v == i1v) cycle
               e1 = vb(:, i2v) - vb(:, i1v)
               e2 = vb(:, i3v) - vb(:, i1v)
               fn = cross3(e1, e2)
               if (dot_product(fn, fn) <= 1.0e-36_R8P) cycle
               navg = nb(:, i1v) + nb(:, i2v) + nb(:, i3v)
               if (dot_product(fn, navg) < 0.0_R8P) then
                  call push_triangle(tb, nt, tcap, i1v, i3v, i2v)
               else
                  call push_triangle(tb, nt, tcap, i1v, i2v, i3v)
               endif
            enddo
         enddo
      enddo
      tmp = cur ; cur = nxt ; nxt = tmp
   enddo

   call finalize_extracted(iso, vb, nb, sb, tb, nv, nt, has_col, color_name)
   endsubroutine extract_curvilinear_core

   !--- Unstructured Marching Tetrahedra & exterior boundary extraction ------------------------------------------------

   subroutine extract_unstructured(self, mesh, expr, level, iostat, iomsg, color_expr, color_name)
   !< Extract a watertight Marching Tetrahedra isosurface `expr = level` on a 3D `unstructured_mesh_object`.
   !<
   !< Decomposes every 3D cell (`VTK_TETRA`, `VTK_PYRAMID`, `VTK_WEDGE`, `VTK_HEXAHEDRON`) using the mesh's
   !< deterministic minimum-vertex-ID diagonal rule, deduplicates cut vertices along shared edges via an
   !< open-addressing hash table, interpolates smooth unit gradient normals (`-grad(f)/|grad(f)|`) from the
   !< 2nd-order WLS nodal gradient, and aligns triangle winding with the gradient normal.
   class(isosurface_object),       intent(inout)        :: self       !< Output isosurface.
   type(unstructured_mesh_object), intent(in)           :: mesh       !< Input 3D unstructured mesh.
   character(len=*),               intent(in)           :: expr       !< Isosurface field expression.
   real(R8P),                      intent(in)           :: level      !< Isosurface threshold.
   integer(I4P),                   intent(out)          :: iostat     !< 0 on success.
   character(len=:), allocatable,  intent(out)          :: iomsg      !< Error message.
   character(len=*),               intent(in), optional :: color_expr !< Optional secondary scalar expression.
   character(len=*),               intent(in), optional :: color_name !< Secondary scalar name.
   real(R8P),    allocatable                            :: fvals(:), cvals(:), gx(:), gy(:), gz(:) !< Nodal fields.
   real(R8P),    allocatable                            :: vb(:,:), nb(:,:), sb(:)                 !< Dynamic buffers.
   integer(I4P), allocatable                            :: tb(:,:)                                 !< Triangle buffer.
   integer(I8P), allocatable                            :: hkeys(:)                                !< Edge hash keys.
   integer(I4P), allocatable                            :: hvals(:)                                !< Edge vertex IDs.
   integer(I4P)                                         :: hcap, hused                             !< Hash table sizes.
   integer(I4P)                                         :: nv, nt, vcap, tcap                      !< Mesh buffers.
   integer(I4P)                                         :: c, cs, ce, k, ntets, t, mask, vid       !< Counters.
   integer(I4P)                                         :: n_in, n_out, in_idx(4), out_idx(4)      !< Tet split.
   integer(I4P)                                         :: qv(4), a, b, d, e                       !< Quad/tri corners.
   integer(I4P)                                         :: tvid(4, 12), gids(4)                    !< Tet vertex IDs.
   logical                                              :: tcen(4, 12), has_col, skip_cell         !< Flags.
   real(R8P)                                            :: txyz(3, 4, 12), fmin, fmax              !< Tet coords/range.
   real(R8P)                                            :: fv(4), cv(4), tg(3, 4)                  !< Tet corner data.
   real(R8P)                                            :: fc_cent, cc_cent, gc_cent(3)            !< Hex center data.
   real(R8P)                                            :: e1(3), e2(3), fn(3), navg(3)            !< Orientation.
   character(len=:), allocatable                        :: cname                                   !< Color name.
   integer(I8P)                                         :: stride                                  !< Hash key stride.
   integer(I4P), allocatable                            :: tet_conn(:,:)                           !< Pure-tet connectivity.
   real(R4P),    allocatable                            :: vg(:,:,:), ng(:,:,:), sg(:,:)           !< GPU output tris.
   integer(I4P)                                         :: n_gpu_tris, t_k, v0                     !< GPU counters.
   logical                                              :: all_tets, ran_gpu                       !< GPU flags.

   call self%free()
   iostat = 0_I4P
   iomsg = ''
   if (mesh%n_cells < 1_I4P .or. mesh%n_points < 4_I4P) then
      call fail('extract_unstructured: unstructured mesh is empty', iostat, iomsg)
      return
   endif
   if (mesh%is_2d) then
      call fail('extract_unstructured: 3D isosurface requires a 3D unstructured mesh', iostat, iomsg)
      return
   endif

   call eval_unstructured_field(mesh, expr, fvals, iostat, iomsg)
   if (iostat /= 0_I4P) return
   call nodal_gradient(mesh, fvals, gx, gy, gz)

   has_col = .false.
   cname = ''
   if (present(color_expr)) then
      if (len_trim(color_expr) > 0) then
         has_col = .true.
         call eval_unstructured_field(mesh, color_expr, cvals, iostat, iomsg)
         if (iostat /= 0_I4P) return
         if (present(color_name)) then
            if (len_trim(color_name) > 0) cname = trim(color_name)
         endif
         if (len_trim(cname) == 0) cname = trim(adjustl(color_expr))
      endif
   endif

   ! Fast atomic-free FUNDAL GPU path for pure-tetrahedral meshes
   if (gpu_is_available() .and. mesh%n_cells >= 2048_I4P) then
      all_tets = all(mesh%cell_types(1:mesh%n_cells) == VTK_TETRA)
      if (all_tets) then
         allocate(tet_conn(4, mesh%n_cells))
         do c = 1_I4P, mesh%n_cells
            cs = mesh%cell_start(c)
            tet_conn(1:4, c) = mesh%conn(cs:cs + 3_I4P)
         enddo
         if (has_col) then
            call extract_tets_gpu_mt(mesh%xyz, tet_conn, fvals, gx, gy, gz, level, vg, ng, sg, n_gpu_tris, &
                                     .true., cvals, ran_gpu)
         else
            call extract_tets_gpu_mt(mesh%xyz, tet_conn, fvals, gx, gy, gz, level, vg, ng, sg, n_gpu_tris, &
                                     .false., ran_on_gpu=ran_gpu)
         endif
         deallocate(tet_conn)
         if (ran_gpu) then
            self%n_triangles = n_gpu_tris
            self%n_vertices  = 3_I4P * n_gpu_tris
            allocate(self%vertices(3, self%n_vertices), self%normals(3, self%n_vertices), self%triangles(3, n_gpu_tris))
            if (has_col) then
               allocate(self%scalars(self%n_vertices))
               self%scalar_name = cname
            endif
            do t_k = 1_I4P, n_gpu_tris
               v0 = 3_I4P * (t_k - 1_I4P)
               self%vertices(:, v0 + 1_I4P) = real(vg(:, 1, t_k), R8P)
               self%vertices(:, v0 + 2_I4P) = real(vg(:, 2, t_k), R8P)
               self%vertices(:, v0 + 3_I4P) = real(vg(:, 3, t_k), R8P)
               self%normals(:,  v0 + 1_I4P) = real(ng(:, 1, t_k), R8P)
               self%normals(:,  v0 + 2_I4P) = real(ng(:, 2, t_k), R8P)
               self%normals(:,  v0 + 3_I4P) = real(ng(:, 3, t_k), R8P)
               self%triangles(1, t_k) = v0 + 1_I4P
               self%triangles(2, t_k) = v0 + 2_I4P
               self%triangles(3, t_k) = v0 + 3_I4P
               if (has_col) then
                  self%scalars(v0 + 1_I4P) = real(sg(1, t_k), R8P)
                  self%scalars(v0 + 2_I4P) = real(sg(2, t_k), R8P)
                  self%scalars(v0 + 3_I4P) = real(sg(3, t_k), R8P)
               endif
            enddo
            call self%update_bounds()
            return
         endif
      endif
   endif

   vcap = 1024_I4P
   tcap = 2048_I4P
   nv = 0_I4P
   nt = 0_I4P
   allocate(vb(3, vcap), nb(3, vcap), tb(3, tcap))
   if (has_col) then
      allocate(sb(vcap))
   else
      allocate(sb(0))
   endif

   hcap = 4096_I4P
   hused = 0_I4P
   allocate(hkeys(hcap), hvals(hcap))
   hkeys = -1_I8P
   hvals = 0_I4P
   stride = int(mesh%n_points, I8P) + int(mesh%n_cells, I8P) + 2_I8P

   do c = 1_I4P, mesh%n_cells
      cs = mesh%cell_start(c)
      ce = mesh%cell_start(c + 1_I4P) - 1_I4P
      fmin = huge(1.0_R8P)
      fmax = -huge(1.0_R8P)
      skip_cell = .false.
      do k = cs, ce
         vid = mesh%conn(k)
         if (.not. ieee_is_finite(fvals(vid))) then
            skip_cell = .true.
            exit
         endif
         fmin = min(fmin, fvals(vid))
         fmax = max(fmax, fvals(vid))
      enddo
      if (skip_cell) cycle
      if (fmax < level .or. fmin > level) cycle

      fc_cent = 0.0_R8P
      cc_cent = 0.0_R8P
      gc_cent = 0.0_R8P
      if (mesh%cell_types(c) == VTK_HEXAHEDRON) then
         do k = cs, ce
            vid = mesh%conn(k)
            fc_cent = fc_cent + fvals(vid)
            gc_cent(1) = gc_cent(1) + gx(vid)
            gc_cent(2) = gc_cent(2) + gy(vid)
            gc_cent(3) = gc_cent(3) + gz(vid)
            if (has_col) cc_cent = cc_cent + cvals(vid)
         enddo
         fc_cent = 0.125_R8P * fc_cent
         gc_cent = 0.125_R8P * gc_cent
         if (has_col) cc_cent = 0.125_R8P * cc_cent
      endif

      call mesh%decompose_cell_to_tets(c, txyz, tvid, tcen, ntets)
      do t = 1_I4P, ntets
         mask = 0_I4P
         n_in = 0_I4P
         n_out = 0_I4P
         do k = 1_I4P, 4_I4P
            if (tcen(k, t)) then
               fv(k) = fc_cent
               tg(:, k) = gc_cent
               if (has_col) cv(k) = cc_cent
               gids(k) = mesh%n_points + c
            else
               vid = tvid(k, t)
               fv(k) = fvals(vid)
               tg(1, k) = gx(vid)
               tg(2, k) = gy(vid)
               tg(3, k) = gz(vid)
               if (has_col) cv(k) = cvals(vid)
               gids(k) = vid
            endif
            if (fv(k) < level) then
               mask = ior(mask, ishft(1_I4P, k - 1_I4P))
               n_in = n_in + 1_I4P
               in_idx(n_in) = k
            else
               n_out = n_out + 1_I4P
               out_idx(n_out) = k
            endif
         enddo
         if (mask == 0_I4P .or. mask == 15_I4P) cycle

         if (n_in == 1_I4P .or. n_out == 1_I4P) then
            if (n_in == 1_I4P) then
               a = in_idx(1) ; b = out_idx(1) ; d = out_idx(2) ; e = out_idx(3)
            else
               a = out_idx(1) ; b = in_idx(1) ; d = in_idx(2) ; e = in_idx(3)
            endif
            call tet_cut_vertex(a, b, qv(1))
            call tet_cut_vertex(a, d, qv(2))
            call tet_cut_vertex(a, e, qv(3))
            if (qv(1) /= qv(2) .and. qv(2) /= qv(3) .and. qv(3) /= qv(1)) then
               e1 = vb(:, qv(2)) - vb(:, qv(1))
               e2 = vb(:, qv(3)) - vb(:, qv(1))
               fn = cross3(e1, e2)
               navg = nb(:, qv(1)) + nb(:, qv(2)) + nb(:, qv(3))
               if (dot_product(fn, navg) < 0.0_R8P) then
                  call push_triangle(tb, nt, tcap, qv(1), qv(3), qv(2))
               else
                  call push_triangle(tb, nt, tcap, qv(1), qv(2), qv(3))
               endif
            endif
         else
            a = in_idx(1) ; b = in_idx(2) ; d = out_idx(1) ; e = out_idx(2)
            call tet_cut_vertex(a, d, qv(1))
            call tet_cut_vertex(a, e, qv(2))
            call tet_cut_vertex(b, e, qv(3))
            call tet_cut_vertex(b, d, qv(4))
            e1 = vb(:, qv(2)) - vb(:, qv(1))
            e2 = vb(:, qv(3)) - vb(:, qv(1))
            fn = cross3(e1, e2)
            navg = nb(:, qv(1)) + nb(:, qv(2)) + nb(:, qv(3))
            if (dot_product(fn, navg) < 0.0_R8P) then
               if (qv(1) /= qv(3) .and. qv(3) /= qv(2) .and. qv(2) /= qv(1)) &
                  call push_triangle(tb, nt, tcap, qv(1), qv(3), qv(2))
               if (qv(1) /= qv(4) .and. qv(4) /= qv(3) .and. qv(3) /= qv(1)) &
                  call push_triangle(tb, nt, tcap, qv(1), qv(4), qv(3))
            else
               if (qv(1) /= qv(2) .and. qv(2) /= qv(3) .and. qv(3) /= qv(1)) &
                  call push_triangle(tb, nt, tcap, qv(1), qv(2), qv(3))
               if (qv(1) /= qv(3) .and. qv(3) /= qv(4) .and. qv(4) /= qv(1)) &
                  call push_triangle(tb, nt, tcap, qv(1), qv(3), qv(4))
            endif
         endif
      enddo
   enddo

   if (has_col) then
      call finalize_extracted(self, vb, nb, sb, tb, nv, nt, .true., cname)
   else
      call finalize_extracted(self, vb, nb, sb, tb, nv, nt, .false.)
   endif
   contains
      subroutine tet_cut_vertex(i1, i2, out_vid)
      !< Look up or create the deduplicated cut vertex along tet edge `(i1, i2)`.
      integer(I4P), intent(in)  :: i1, i2  !< Local tet corner indices (`1..4`).
      integer(I4P), intent(out) :: out_vid !< Global isosurface vertex index.
      integer(I4P)              :: lo_l, hi_l !< Ordered local endpoints (by global ID).
      integer(I8P)              :: g_lo, g_hi, ekey !< Canonical edge key.
      real(R8P)                 :: fa, fb, denom, tpar, p(3), gn(3), gnorm, sc !< Interpolated state.

      if (gids(i1) <= gids(i2)) then
         lo_l = i1 ; hi_l = i2
      else
         lo_l = i2 ; hi_l = i1
      endif
      g_lo = int(gids(lo_l), I8P)
      g_hi = int(gids(hi_l), I8P)
      ekey = g_lo * stride + g_hi

      out_vid = edge_hash_lookup(hkeys, hvals, hcap, ekey)
      if (out_vid > 0_I4P) return

      fa = fv(lo_l)
      fb = fv(hi_l)
      denom = fb - fa
      if (abs(denom) <= 1.0e-30_R8P) then
         tpar = 0.5_R8P
      else
         tpar = min(1.0_R8P, max(0.0_R8P, (level - fa) / denom))
      endif
      p = txyz(:, lo_l, t) + tpar * (txyz(:, hi_l, t) - txyz(:, lo_l, t))
      gn = -(tg(:, lo_l) + tpar * (tg(:, hi_l) - tg(:, lo_l)))
      gnorm = sqrt(dot_product(gn, gn))
      if (gnorm > 1.0e-30_R8P) then
         gn = gn / gnorm
      else
         gn = 0.0_R8P
      endif
      sc = 0.0_R8P
      if (has_col) sc = cv(lo_l) + tpar * (cv(hi_l) - cv(lo_l))
      call push_vertex(vb, nb, sb, has_col, nv, vcap, p, gn, sc, out_vid)
      call edge_hash_insert(hkeys, hvals, hcap, hused, ekey, out_vid)
      endsubroutine tet_cut_vertex
   endsubroutine extract_unstructured

   subroutine extract_boundary(self, mesh, iostat, iomsg, expr, color_name)
   !< Extract the exterior boundary surface of an `unstructured_mesh_object` as an `isosurface_object`.
   !<
   !< For 3D meshes, collects every cell boundary face triangle (splitting quad faces deterministically by
   !< minimum global vertex ID), discards interior shared triangles appearing twice, keeps exterior faces
   !< appearing once with outward winding, and computes smooth area-weighted vertex normals.
   !< For 2D meshes, emits the triangulated 2D mesh sheet directly.
   !< Optional `expr` evaluates a scalar field onto the boundary vertices for colormap shading.
   class(isosurface_object),       intent(inout)        :: self       !< Output boundary surface.
   type(unstructured_mesh_object), intent(in)           :: mesh       !< Input unstructured mesh.
   integer(I4P),                   intent(out)          :: iostat     !< 0 on success.
   character(len=:), allocatable,  intent(out)          :: iomsg      !< Error message.
   character(len=*),               intent(in), optional :: expr       !< Optional scalar expression.
   character(len=*),               intent(in), optional :: color_name !< Secondary scalar name.
   integer(I4P), allocatable                            :: skey(:,:), ftri(:,:), vmap(:), btris(:,:) !< Face & map arrays.
   real(R8P),    allocatable                            :: cvals(:), bverts(:,:), bscals(:)          !< Output buffers.
   integer(I4P)                                         :: c, cs, nfaces, nf_max, i, nv, nt, v(8)    !< Counters.
   integer(I4P)                                         :: f, vid                                    !< Face indices.
   real(R8P)                                            :: cent(3)                                   !< Cell centroid.
   logical                                              :: has_col, is_ext                           !< Flags.
   character(len=:), allocatable                        :: cname                                     !< Scalar name.
   integer(I4P), parameter                              :: HEX_F(4, 6) = reshape([ &
      1_I4P, 4_I4P, 3_I4P, 2_I4P, 5_I4P, 6_I4P, 7_I4P, 8_I4P, &
      1_I4P, 2_I4P, 6_I4P, 5_I4P, 4_I4P, 8_I4P, 7_I4P, 3_I4P, &
      1_I4P, 5_I4P, 8_I4P, 4_I4P, 2_I4P, 3_I4P, 7_I4P, 6_I4P], [4, 6])
   integer(I4P), parameter                              :: WDG_Q(4, 3) = reshape([ &
      1_I4P, 4_I4P, 5_I4P, 2_I4P, 2_I4P, 5_I4P, 6_I4P, 3_I4P, 3_I4P, 6_I4P, 4_I4P, 1_I4P], [4, 3])

   call self%free()
   iostat = 0_I4P
   iomsg = ''
   if (mesh%n_cells < 1_I4P .or. mesh%n_points < 3_I4P) then
      call fail('extract_boundary: unstructured mesh is empty', iostat, iomsg)
      return
   endif

   has_col = .false.
   cname = ''
   if (present(expr)) then
      if (len_trim(expr) > 0) then
         has_col = .true.
         call eval_unstructured_field(mesh, expr, cvals, iostat, iomsg)
         if (iostat /= 0_I4P) return
         if (present(color_name)) then
            if (len_trim(color_name) > 0) cname = trim(color_name)
         endif
         if (len_trim(cname) == 0) cname = trim(adjustl(expr))
      endif
   endif

   ! Upper bound on face triangles
   nf_max = 0_I4P
   do c = 1_I4P, mesh%n_cells
      select case (mesh%cell_types(c))
      case (VTK_TRIANGLE)   ; nf_max = nf_max + 1_I4P
      case (VTK_QUAD)       ; nf_max = nf_max + 2_I4P
      case (VTK_TETRA)      ; nf_max = nf_max + 4_I4P
      case (VTK_PYRAMID)    ; nf_max = nf_max + 6_I4P
      case (VTK_WEDGE)      ; nf_max = nf_max + 8_I4P
      case (VTK_HEXAHEDRON) ; nf_max = nf_max + 12_I4P
      endselect
   enddo
   if (nf_max < 1_I4P) return

   allocate(skey(3, nf_max), ftri(3, nf_max))
   nfaces = 0_I4P

   do c = 1_I4P, mesh%n_cells
      cs = mesh%cell_start(c)
      cent = mesh%cell_centroid(c)
      select case (mesh%cell_types(c))
      case (VTK_TRIANGLE)
         v(1:3) = mesh%conn(cs:cs + 2_I4P)
         call add_face_tri(v(1), v(2), v(3), .false.)
      case (VTK_QUAD)
         v(1:4) = mesh%conn(cs:cs + 3_I4P)
         call add_face_quad(v(1), v(2), v(3), v(4), .false.)
      case (VTK_TETRA)
         v(1:4) = mesh%conn(cs:cs + 3_I4P)
         call add_face_tri(v(1), v(3), v(2), .true.)
         call add_face_tri(v(1), v(2), v(4), .true.)
         call add_face_tri(v(2), v(3), v(4), .true.)
         call add_face_tri(v(3), v(1), v(4), .true.)
      case (VTK_PYRAMID)
         v(1:5) = mesh%conn(cs:cs + 4_I4P)
         call add_face_quad(v(1), v(4), v(3), v(2), .true.)
         call add_face_tri(v(1), v(2), v(5), .true.)
         call add_face_tri(v(2), v(3), v(5), .true.)
         call add_face_tri(v(3), v(4), v(5), .true.)
         call add_face_tri(v(4), v(1), v(5), .true.)
      case (VTK_WEDGE)
         v(1:6) = mesh%conn(cs:cs + 5_I4P)
         call add_face_tri(v(1), v(2), v(3), .true.)
         call add_face_tri(v(4), v(6), v(5), .true.)
         do f = 1_I4P, 3_I4P
            call add_face_quad(v(WDG_Q(1, f)), v(WDG_Q(2, f)), v(WDG_Q(3, f)), v(WDG_Q(4, f)), .true.)
         enddo
      case (VTK_HEXAHEDRON)
         v(1:8) = mesh%conn(cs:cs + 7_I4P)
         do f = 1_I4P, 6_I4P
            call add_face_quad(v(HEX_F(1, f)), v(HEX_F(2, f)), v(HEX_F(3, f)), v(HEX_F(4, f)), .true.)
         enddo
      endselect
   enddo

   if (.not. mesh%is_2d .and. nfaces > 1_I4P) call heapsort_tri_keys(skey, ftri, nfaces)

   ! Count exterior triangles (unique canonical keys for 3D; all for 2D)
   nt = 0_I4P
   do i = 1_I4P, nfaces
      if (mesh%is_2d) then
         is_ext = .true.
      else
         is_ext = .true.
         if (i > 1_I4P) then
            if (all(skey(:, i) == skey(:, i - 1_I4P))) is_ext = .false.
         endif
         if (is_ext .and. i < nfaces) then
            if (all(skey(:, i) == skey(:, i + 1_I4P))) is_ext = .false.
         endif
      endif
      if (is_ext) nt = nt + 1_I4P
   enddo
   if (nt < 1_I4P) return

   allocate(vmap(mesh%n_points), btris(3, nt))
   vmap = 0_I4P
   nv = 0_I4P
   nt = 0_I4P
   do i = 1_I4P, nfaces
      if (mesh%is_2d) then
         is_ext = .true.
      else
         is_ext = .true.
         if (i > 1_I4P) then
            if (all(skey(:, i) == skey(:, i - 1_I4P))) is_ext = .false.
         endif
         if (is_ext .and. i < nfaces) then
            if (all(skey(:, i) == skey(:, i + 1_I4P))) is_ext = .false.
         endif
      endif
      if (.not. is_ext) cycle
      nt = nt + 1_I4P
      do f = 1_I4P, 3_I4P
         vid = ftri(f, i)
         if (vmap(vid) == 0_I4P) then
            nv = nv + 1_I4P
            vmap(vid) = nv
         endif
         btris(f, nt) = vmap(vid)
      enddo
   enddo

   allocate(bverts(3, nv))
   if (has_col) allocate(bscals(nv))
   do vid = 1_I4P, mesh%n_points
      if (vmap(vid) > 0_I4P) then
         bverts(:, vmap(vid)) = mesh%xyz(:, vid)
         if (has_col) bscals(vmap(vid)) = cvals(vid)
      endif
   enddo

   if (has_col) then
      call self%set_mesh(bverts, btris, scalars=bscals, scalar_name=cname)
   else
      call self%set_mesh(bverts, btris)
   endif
   contains
      subroutine add_face_tri(v1, v2, v3, orient_out)
      integer(I4P), intent(in) :: v1, v2, v3
      logical,      intent(in) :: orient_out
      integer(I4P)             :: o1, o2, o3, s1, s2, s3, tmp
      real(R8P)                :: p1(3), p2(3), p3(3), fn(3), fc(3)

      o1 = v1 ; o2 = v2 ; o3 = v3
      if (orient_out) then
         p1 = mesh%xyz(:, o1) ; p2 = mesh%xyz(:, o2) ; p3 = mesh%xyz(:, o3)
         fn = cross3(p2 - p1, p3 - p1)
         fc = (p1 + p2 + p3) / 3.0_R8P - cent
         if (dot_product(fn, fc) < 0.0_R8P) then
            tmp = o2 ; o2 = o3 ; o3 = tmp
         endif
      endif
      s1 = o1 ; s2 = o2 ; s3 = o3
      if (s1 > s2) then ; tmp = s1 ; s1 = s2 ; s2 = tmp ; endif
      if (s2 > s3) then ; tmp = s2 ; s2 = s3 ; s3 = tmp ; endif
      if (s1 > s2) then ; tmp = s1 ; s1 = s2 ; s2 = tmp ; endif
      nfaces = nfaces + 1_I4P
      skey(:, nfaces) = [s1, s2, s3]
      ftri(:, nfaces) = [o1, o2, o3]
      endsubroutine add_face_tri

      subroutine add_face_quad(q1, q2, q3, q4, orient_out)
      integer(I4P), intent(in) :: q1, q2, q3, q4
      logical,      intent(in) :: orient_out

      if (min(q1, q3) < min(q2, q4)) then
         call add_face_tri(q1, q2, q3, orient_out)
         call add_face_tri(q1, q3, q4, orient_out)
      else
         call add_face_tri(q1, q2, q4, orient_out)
         call add_face_tri(q2, q3, q4, orient_out)
      endif
      endsubroutine add_face_quad
   endsubroutine extract_boundary

   pure function edge_hash_slot(key, cap) result(slot)
   !< Hash a positive 64-bit edge key into `1..cap` (where `cap` is a power of 2).
   integer(I8P), intent(in) :: key
   integer(I4P), intent(in) :: cap
   integer(I4P)             :: slot
   integer(I8P)             :: h

   h = ieor(key, ishft(key, -17))
   h = ieor(h * 2685821657736338717_I8P, ishft(h, -23))
   slot = int(iand(h, int(cap - 1_I4P, I8P)), I4P) + 1_I4P
   endfunction edge_hash_slot

   pure function edge_hash_lookup(hkeys, hvals, hcap, key) result(vid)
   !< Look up `key` in open-addressing edge hash table, returning vertex id or 0.
   integer(I8P), intent(in) :: hkeys(:)
   integer(I4P), intent(in) :: hvals(:), hcap
   integer(I8P), intent(in) :: key
   integer(I4P)             :: vid, slot

   vid = 0_I4P
   slot = edge_hash_slot(key, hcap)
   do
      if (hkeys(slot) == key) then
         vid = hvals(slot)
         return
      elseif (hkeys(slot) < 0_I8P) then
         return
      endif
      slot = slot + 1_I4P
      if (slot > hcap) slot = 1_I4P
   enddo
   endfunction edge_hash_lookup

   subroutine edge_hash_insert(hkeys, hvals, hcap, hused, key, vid)
   !< Insert `(key, vid)` into open-addressing edge hash table, doubling capacity at 65% load.
   integer(I8P), allocatable, intent(inout) :: hkeys(:)
   integer(I4P), allocatable, intent(inout) :: hvals(:)
   integer(I4P),              intent(inout) :: hcap, hused
   integer(I8P),              intent(in)    :: key
   integer(I4P),              intent(in)    :: vid
   integer(I8P), allocatable                :: nk(:)
   integer(I4P), allocatable                :: nv(:)
   integer(I4P)                             :: ncap, i, slot

   if (hused * 10_I4P >= hcap * 6_I4P) then
      ncap = 2_I4P * hcap
      allocate(nk(ncap), nv(ncap))
      nk = -1_I8P
      nv = 0_I4P
      do i = 1_I4P, hcap
         if (hkeys(i) < 0_I8P) cycle
         slot = edge_hash_slot(hkeys(i), ncap)
         do while (nk(slot) >= 0_I8P)
            slot = slot + 1_I4P
            if (slot > ncap) slot = 1_I4P
         enddo
         nk(slot) = hkeys(i)
         nv(slot) = hvals(i)
      enddo
      call move_alloc(nk, hkeys)
      call move_alloc(nv, hvals)
      hcap = ncap
   endif

   slot = edge_hash_slot(key, hcap)
   do while (hkeys(slot) >= 0_I8P)
      if (hkeys(slot) == key) then
         hvals(slot) = vid
         return
      endif
      slot = slot + 1_I4P
      if (slot > hcap) slot = 1_I4P
   enddo
   hkeys(slot) = key
   hvals(slot) = vid
   hused = hused + 1_I4P
   endsubroutine edge_hash_insert

   pure subroutine heapsort_tri_keys(skey, ftri, n)
   !< In-place worst-case $O(n \log n)$ heapsort of triangle keys `skey(3, 1:n)` and payload `ftri(3, 1:n)`.
   integer(I4P), intent(inout) :: skey(:,:), ftri(:,:)
   integer(I4P), intent(in)    :: n
   integer(I4P)                :: i, j, tk(3), tf(3)

   do i = n / 2_I4P, 1_I4P, -1_I4P
      call sift_down_tri(skey, ftri, i, n)
   enddo
   do j = n, 2_I4P, -1_I4P
      tk = skey(:, 1) ; skey(:, 1) = skey(:, j) ; skey(:, j) = tk
      tf = ftri(:, 1) ; ftri(:, 1) = ftri(:, j) ; ftri(:, j) = tf
      call sift_down_tri(skey, ftri, 1_I4P, j - 1_I4P)
   enddo
   endsubroutine heapsort_tri_keys

   pure subroutine sift_down_tri(skey, ftri, root_in, limit)
   !< Sift down element `root_in` inside max-heap `1..limit`.
   integer(I4P), intent(inout) :: skey(:,:), ftri(:,:)
   integer(I4P), intent(in)    :: root_in, limit
   integer(I4P)                :: root, child, tk(3), tf(3)

   root = root_in
   do
      child = 2_I4P * root
      if (child > limit) exit
      if (child + 1_I4P <= limit) then
         if (tri_key_lt(skey(:, child), skey(:, child + 1_I4P))) child = child + 1_I4P
      endif
      if (tri_key_lt(skey(:, root), skey(:, child))) then
         tk = skey(:, root) ; skey(:, root) = skey(:, child) ; skey(:, child) = tk
         tf = ftri(:, root) ; ftri(:, root) = ftri(:, child) ; ftri(:, child) = tf
         root = child
      else
         exit
      endif
   enddo
   endsubroutine sift_down_tri

   pure function tri_key_lt(a, b) result(yes)
   !< Lexicographical `<` on sorted 3-vertex triangle keys.
   integer(I4P), intent(in) :: a(3), b(3)
   logical                  :: yes

   if (a(1) /= b(1)) then
      yes = a(1) < b(1)
   elseif (a(2) /= b(2)) then
      yes = a(2) < b(2)
   else
      yes = a(3) < b(3)
   endif
   endfunction tri_key_lt

   subroutine finalize_extracted(iso, vb, nb, sb, tb, nv, nt, has_col, color_name)
   !< Trim buffers into `iso`, repair any zero gradient normals via incident facets, and update bounds.
   type(isosurface_object), intent(inout)        :: iso            !< Output isosurface.
   real(R8P),               intent(in)           :: vb(:,:), nb(:,:) !< Vertex & normal buffers.
   real(R8P),               intent(in)           :: sb(:)          !< Scalar buffer.
   integer(I4P),            intent(in)           :: tb(:,:)        !< Triangle buffer.
   integer(I4P),            intent(in)           :: nv, nt         !< Counts.
   logical,                 intent(in)           :: has_col        !< Has scalar.
   character(len=*),        intent(in), optional :: color_name     !< Scalar name.
   real(R8P), allocatable                        :: fallback(:,:)  !< Area-weighted fallback normals.
   integer(I4P)                                  :: v, t, i1, i2, i3 !< Counters.
   real(R8P)                                     :: fn(3), nrm     !< Facet normal & norm.
   logical                                       :: need_fallback  !< Any zero gradient normal.

   if (nv <= 0_I4P .or. nt <= 0_I4P) return
   iso%n_vertices = nv
   iso%n_triangles = nt
   allocate(iso%vertices(3, nv), iso%normals(3, nv), iso%triangles(3, nt))
   iso%vertices = vb(:, 1:nv)
   iso%normals = nb(:, 1:nv)
   iso%triangles = tb(:, 1:nt)
   if (has_col) then
      allocate(iso%scalars(nv))
      iso%scalars = sb(1:nv)
      if (present(color_name)) iso%scalar_name = trim(color_name)
   endif

   need_fallback = .false.
   do v = 1_I4P, nv
      if (dot_product(iso%normals(:, v), iso%normals(:, v)) < 0.25_R8P) then
         need_fallback = .true.
         exit
      endif
   enddo
   if (need_fallback) then
      allocate(fallback(3, nv))
      fallback = 0.0_R8P
      do t = 1_I4P, nt
         i1 = iso%triangles(1, t)
         i2 = iso%triangles(2, t)
         i3 = iso%triangles(3, t)
         fn = cross3(iso%vertices(:, i2) - iso%vertices(:, i1), iso%vertices(:, i3) - iso%vertices(:, i1))
         fallback(:, i1) = fallback(:, i1) + fn
         fallback(:, i2) = fallback(:, i2) + fn
         fallback(:, i3) = fallback(:, i3) + fn
      enddo
      do v = 1_I4P, nv
         if (dot_product(iso%normals(:, v), iso%normals(:, v)) < 0.25_R8P) then
            nrm = sqrt(dot_product(fallback(:, v), fallback(:, v)))
            if (nrm > 1.0e-30_R8P) then
               iso%normals(:, v) = fallback(:, v) / nrm
            else
               iso%normals(:, v) = [0.0_R8P, 0.0_R8P, 1.0_R8P]
            endif
         endif
      enddo
   endif
   call iso%update_bounds()
   endsubroutine finalize_extracted

   !--- Gradient helpers -----------------------------------------------------------------------------------------------

   pure subroutine compute_rectilinear_gradient(f, x, y, z, gx, gy, gz)
   !< Compute central-difference gradient (one-sided at boundaries) on a rectilinear 3D grid.
   real(R8P),              intent(in)  :: f(:,:,:)               !< Scalar `(nx, ny, nz)`.
   real(R8P),              intent(in)  :: x(:), y(:), z(:)       !< Axis coordinates.
   real(R8P), allocatable, intent(out) :: gx(:,:,:), gy(:,:,:), gz(:,:,:) !< Gradient components.
   integer(I4P)                        :: nx, ny, nz, i, j, k    !< Dimensions & indices.
   real(R8P)                           :: inv_dx, inv_dy, inv_dz !< Reciprocal spacings.

   nx = size(f, 1, kind=I4P)
   ny = size(f, 2, kind=I4P)
   nz = size(f, 3, kind=I4P)
   allocate(gx(nx, ny, nz), gy(nx, ny, nz), gz(nx, ny, nz))

   do k = 1_I4P, nz
      do j = 1_I4P, ny
         if (nx > 1_I4P) then
            gx(1, j, k) = (f(2, j, k) - f(1, j, k)) / max(x(2) - x(1), 1.0e-30_R8P)
            do i = 2_I4P, nx - 1_I4P
               inv_dx = 1.0_R8P / max(x(i + 1_I4P) - x(i - 1_I4P), 1.0e-30_R8P)
               gx(i, j, k) = (f(i + 1_I4P, j, k) - f(i - 1_I4P, j, k)) * inv_dx
            enddo
            gx(nx, j, k) = (f(nx, j, k) - f(nx - 1_I4P, j, k)) / max(x(nx) - x(nx - 1_I4P), 1.0e-30_R8P)
         else
            gx(:, j, k) = 0.0_R8P
         endif
      enddo
   enddo

   do k = 1_I4P, nz
      if (ny > 1_I4P) then
         inv_dy = 1.0_R8P / max(y(2) - y(1), 1.0e-30_R8P)
         gy(:, 1, k) = (f(:, 2, k) - f(:, 1, k)) * inv_dy
         do j = 2_I4P, ny - 1_I4P
            inv_dy = 1.0_R8P / max(y(j + 1_I4P) - y(j - 1_I4P), 1.0e-30_R8P)
            gy(:, j, k) = (f(:, j + 1_I4P, k) - f(:, j - 1_I4P, k)) * inv_dy
         enddo
         inv_dy = 1.0_R8P / max(y(ny) - y(ny - 1_I4P), 1.0e-30_R8P)
         gy(:, ny, k) = (f(:, ny, k) - f(:, ny - 1_I4P, k)) * inv_dy
      else
         gy(:, :, k) = 0.0_R8P
      endif
   enddo

   if (nz > 1_I4P) then
      inv_dz = 1.0_R8P / max(z(2) - z(1), 1.0e-30_R8P)
      gz(:, :, 1) = (f(:, :, 2) - f(:, :, 1)) * inv_dz
      do k = 2_I4P, nz - 1_I4P
         inv_dz = 1.0_R8P / max(z(k + 1_I4P) - z(k - 1_I4P), 1.0e-30_R8P)
         gz(:, :, k) = (f(:, :, k + 1_I4P) - f(:, :, k - 1_I4P)) * inv_dz
      enddo
      inv_dz = 1.0_R8P / max(z(nz) - z(nz - 1_I4P), 1.0e-30_R8P)
      gz(:, :, nz) = (f(:, :, nz) - f(:, :, nz - 1_I4P)) * inv_dz
   else
      gz = 0.0_R8P
   endif
   endsubroutine compute_rectilinear_gradient

   pure subroutine compute_curvilinear_gradient(f, pts, gx, gy, gz)
   !< Compute physical-space gradient `grad(f) = J^(-T) [df/dxi, df/deta, df/dzeta]` on a curvilinear grid.
   real(R8P),              intent(in)  :: f(:,:,:)               !< Scalar `(nx, ny, nz)`.
   real(R8P),              intent(in)  :: pts(:,:,:,:)           !< Positions `(3, nx, ny, nz)`.
   real(R8P), allocatable, intent(out) :: gx(:,:,:), gy(:,:,:), gz(:,:,:) !< Physical gradient.
   integer(I4P)                        :: nx, ny, nz, i, j, k, im, ip, jm, jp, km, kp !< Indices.
   real(R8P)                           :: dxi(3), deta(3), dzeta(3), df(3), g(3)      !< Metric vectors & derivatives.
   real(R8P)                           :: s1, s2, s3, det, c1(3), c2(3), c3(3)        !< Scales & cofactors.

   nx = size(f, 1, kind=I4P)
   ny = size(f, 2, kind=I4P)
   nz = size(f, 3, kind=I4P)
   allocate(gx(nx, ny, nz), gy(nx, ny, nz), gz(nx, ny, nz))

   do k = 1_I4P, nz
      km = max(1_I4P, k - 1_I4P) ; kp = min(nz, k + 1_I4P) ; s3 = 1.0_R8P / real(max(kp - km, 1_I4P), R8P)
      do j = 1_I4P, ny
         jm = max(1_I4P, j - 1_I4P) ; jp = min(ny, j + 1_I4P) ; s2 = 1.0_R8P / real(max(jp - jm, 1_I4P), R8P)
         do i = 1_I4P, nx
            im = max(1_I4P, i - 1_I4P) ; ip = min(nx, i + 1_I4P) ; s1 = 1.0_R8P / real(max(ip - im, 1_I4P), R8P)
            dxi   = (pts(:, ip, j, k) - pts(:, im, j, k)) * s1
            deta  = (pts(:, i, jp, k) - pts(:, i, jm, k)) * s2
            dzeta = (pts(:, i, j, kp) - pts(:, i, j, km)) * s3
            df(1) = (f(ip, j, k) - f(im, j, k)) * s1
            df(2) = (f(i, jp, k) - f(i, jm, k)) * s2
            df(3) = (f(i, j, kp) - f(i, j, km)) * s3
            c1 = cross3(deta, dzeta)
            c2 = cross3(dzeta, dxi)
            c3 = cross3(dxi, deta)
            det = dot_product(dxi, c1)
            if (abs(det) > 1.0e-30_R8P) then
               g = (df(1) * c1 + df(2) * c2 + df(3) * c3) / det
            else
               g = 0.0_R8P
            endif
            gx(i, j, k) = g(1)
            gy(i, j, k) = g(2)
            gz(i, j, k) = g(3)
         enddo
      enddo
   enddo
   endsubroutine compute_curvilinear_gradient

   !--- Edge table & dynamic buffer helpers ----------------------------------------------------------------------------

   pure function lookup_edge(e, i, j, cur, nxt, ex, ey, ez) result(vid)
   !< Look up existing vertex id on cube edge `e` (0..11) at `(i, j)` in slab pair `(cur, nxt)`.
   integer(I4P), intent(in) :: e, i, j, cur, nxt       !< Edge & indices.
   integer(I4P), intent(in) :: ex(:,:,:), ey(:,:,:), ez(:,:) !< Edge index tables.
   integer(I4P)             :: vid                     !< Vertex index (0 if not yet created).

   select case (e)
   case (0_I4P)  ; vid = ex(i,         j,         cur)
   case (1_I4P)  ; vid = ey(i + 1_I4P, j,         cur)
   case (2_I4P)  ; vid = ex(i,         j + 1_I4P, cur)
   case (3_I4P)  ; vid = ey(i,         j,         cur)
   case (4_I4P)  ; vid = ex(i,         j,         nxt)
   case (5_I4P)  ; vid = ey(i + 1_I4P, j,         nxt)
   case (6_I4P)  ; vid = ex(i,         j + 1_I4P, nxt)
   case (7_I4P)  ; vid = ey(i,         j,         nxt)
   case (8_I4P)  ; vid = ez(i,         j)
   case (9_I4P)  ; vid = ez(i + 1_I4P, j)
   case (10_I4P) ; vid = ez(i + 1_I4P, j + 1_I4P)
   case (11_I4P) ; vid = ez(i,         j + 1_I4P)
   case default  ; vid = 0_I4P
   endselect
   endfunction lookup_edge

   pure subroutine store_edge(e, i, j, cur, nxt, ex, ey, ez, vid)
   !< Store vertex id `vid` on cube edge `e` (0..11) at `(i, j)` in slab pair `(cur, nxt)`.
   integer(I4P), intent(in)    :: e, i, j, cur, nxt, vid         !< Edge, indices & vertex id.
   integer(I4P), intent(inout) :: ex(:,:,:), ey(:,:,:), ez(:,:)  !< Edge index tables.

   select case (e)
   case (0_I4P)  ; ex(i,         j,         cur) = vid
   case (1_I4P)  ; ey(i + 1_I4P, j,         cur) = vid
   case (2_I4P)  ; ex(i,         j + 1_I4P, cur) = vid
   case (3_I4P)  ; ey(i,         j,         cur) = vid
   case (4_I4P)  ; ex(i,         j,         nxt) = vid
   case (5_I4P)  ; ey(i + 1_I4P, j,         nxt) = vid
   case (6_I4P)  ; ex(i,         j + 1_I4P, nxt) = vid
   case (7_I4P)  ; ey(i,         j,         nxt) = vid
   case (8_I4P)  ; ez(i,         j)              = vid
   case (9_I4P)  ; ez(i + 1_I4P, j)              = vid
   case (10_I4P) ; ez(i + 1_I4P, j + 1_I4P)      = vid
   case (11_I4P) ; ez(i,         j + 1_I4P)      = vid
   endselect
   endsubroutine store_edge

   subroutine push_vertex(vb, nb, sb, has_col, nv, vcap, p, gn, sc, vid)
   !< Append one vertex (growing buffers geometrically when full) and return its 1-based id `vid`.
   real(R8P), allocatable, intent(inout) :: vb(:,:), nb(:,:), sb(:) !< Vertex, normal, scalar buffers.
   logical,                intent(in)    :: has_col                 !< Secondary scalar active.
   integer(I4P),           intent(inout) :: nv, vcap                !< Count & capacity.
   real(R8P),              intent(in)    :: p(3), gn(3), sc         !< Position, normal, scalar.
   integer(I4P),           intent(out)   :: vid                     !< New vertex id.
   real(R8P), allocatable                :: g2(:,:), g1(:)          !< Growth scratch.
   integer(I4P)                          :: ncap                    !< New capacity.

   if (nv >= vcap) then
      ncap = 2_I4P * vcap
      allocate(g2(3, ncap)) ; g2(:, 1:nv) = vb(:, 1:nv) ; call move_alloc(g2, vb)
      allocate(g2(3, ncap)) ; g2(:, 1:nv) = nb(:, 1:nv) ; call move_alloc(g2, nb)
      if (has_col) then
         allocate(g1(ncap)) ; g1(1:nv) = sb(1:nv) ; call move_alloc(g1, sb)
      endif
      vcap = ncap
   endif
   nv = nv + 1_I4P
   vid = nv
   vb(:, nv) = p
   nb(:, nv) = gn
   if (has_col) sb(nv) = sc
   endsubroutine push_vertex

   subroutine push_triangle(tb, nt, tcap, i1, i2, i3)
   !< Append one triangle `(i1, i2, i3)`, growing buffer geometrically when full.
   integer(I4P), allocatable, intent(inout) :: tb(:,:)          !< Triangle buffer.
   integer(I4P),              intent(inout) :: nt, tcap         !< Count & capacity.
   integer(I4P),              intent(in)    :: i1, i2, i3       !< 1-based vertex ids.
   integer(I4P), allocatable                :: grow(:,:)        !< Growth scratch.

   if (nt >= tcap) then
      allocate(grow(3, 2_I4P * tcap))
      grow(:, 1:nt) = tb(:, 1:nt)
      call move_alloc(grow, tb)
      tcap = 2_I4P * tcap
   endif
   nt = nt + 1_I4P
   tb(1, nt) = i1
   tb(2, nt) = i2
   tb(3, nt) = i3
   endsubroutine push_triangle

   pure function cross3(a, b) result(c)
   !< 3D cross product `a x b`.
   real(R8P), intent(in) :: a(3), b(3) !< Input vectors.
   real(R8P)             :: c(3)       !< Result.

   c(1) = a(2) * b(3) - a(3) * b(2)
   c(2) = a(3) * b(1) - a(1) * b(3)
   c(3) = a(1) * b(2) - a(2) * b(1)
   endfunction cross3

   pure subroutine normalize_vectors(v)
   !< Normalize every column of `v(3, :)` to unit length (defaulting zero vectors to `[0, 0, 1]`).
   real(R8P), intent(inout) :: v(:,:) !< Vectors `(3, n)`.
   integer(I4P)             :: i      !< Counter.
   real(R8P)                :: nrm    !< Euclidean norm.

   do i = 1_I4P, size(v, 2, kind=I4P)
      nrm = sqrt(dot_product(v(:, i), v(:, i)))
      if (nrm > 1.0e-30_R8P) then
         v(:, i) = v(:, i) / nrm
      else
         v(:, i) = [0.0_R8P, 0.0_R8P, 1.0_R8P]
      endif
   enddo
   endsubroutine normalize_vectors

   pure function lower_ext(path) result(ext)
   !< Lower-case file extension including the leading dot, or empty string if none.
   character(len=*), intent(in)  :: path !< File path.
   character(len=:), allocatable :: ext  !< Lower-case extension.
   integer(I4P)                  :: n, dot, slash, i, c !< Indices.

   n = len_trim(path)
   dot = index(path(1:n), '.', back=.true.)
   slash = max(index(path(1:n), '/', back=.true.), index(path(1:n), char(92), back=.true.))
   if (dot <= slash .or. dot == 0_I4P) then
      ext = ''
      return
   endif
   allocate(character(len=n - dot + 1_I4P) :: ext)
   do i = dot, n
      c = iachar(path(i:i))
      if (c >= iachar('A') .and. c <= iachar('Z')) c = c + 32_I4P
      ext(i - dot + 1_I4P:i - dot + 1_I4P) = achar(c)
   enddo
   endfunction lower_ext

   pure subroutine fail(msg, iostat, iomsg)
   !< Record an error status and message.
   character(len=*),              intent(in)  :: msg    !< Message.
   integer(I4P),                  intent(out) :: iostat !< Error status (1).
   character(len=:), allocatable, intent(out) :: iomsg  !< Allocated message.

   iostat = 1_I4P
   iomsg = trim(msg)
   endsubroutine fail
endmodule foresight_isosurface
