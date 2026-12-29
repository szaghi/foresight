!< foresight_isosurface_kernels, two-pass atomic-free FUNDAL GPU Marching Cubes & Marching Tetrahedra kernels.

#include "fundal.H"

module foresight_isosurface_kernels
!< foresight_isosurface_kernels, two-pass atomic-free FUNDAL GPU Marching Cubes & Marching Tetrahedra kernels.
!<
!< Implements deterministic, 100% atomic-free GPU isosurface extraction via FUNDAL (paired OpenACC `DEV_OAC` + OpenMP
!< target `DEV_OMP` + compile-time CPU fallback):
!< - **Marching Cubes (`extract_grid_gpu_mc`)**:
!<   - Pass 1 (`mc_count_cells_dev`): FP32 GPU kernel classifies all `(nx-1)*(ny-1)*(nz-1)` cubes and writes exact
!<     triangle counts (`0..4`) with zero atomics.
!<   - Compact active-cell prefix sum gives exact deterministic ascending-cell output offsets (`n_act`, `n_tris`).
!<   - Pass 2 (`mc_emit_tris_dev`): FP32 GPU kernel launches only over `n_act` active cells, computing edge cuts,
!<     central-difference unit gradient normals, optional secondary scalar interpolation, and gradient-aligned triangle
!<     winding directly into flat output arrays.
!< - **Marching Tetrahedra (`extract_tets_gpu_mt`)**:
!<   - Pass 1 (`mt_count_tets_dev`): FP32 GPU kernel classifies all `n_tets` tetrahedra (`0`, `1`, or `2` tris).
!<   - Compact active-tet prefix sum + Pass 2 (`mt_emit_tris_dev`): emits exact triangles with interpolated WLS nodal
!<     gradient normals and optional secondary scalars, zero atomics, 100% bit-reproducible.
use foresight_gpu, only : gpu_init, gpu_is_available, gpu_sync
use foresight_voxel_tables, only : TRIANGLE_TABLE, VERTEX_OFFSET
use fundal, only : dev_alloc, dev_free, dev_memcpy_from_device, dev_memcpy_to_device, mydev
use penf, only : I4P, R4P, R8P

implicit none
private
public :: extract_grid_gpu_mc
public :: extract_tets_gpu_mt
public :: mc_count_cells_dev
public :: mc_emit_tris_dev
public :: mt_count_tets_dev
public :: mt_emit_tris_dev

integer(I4P), parameter :: MC_EDGE_LUT(2, 12) = reshape([0, 1, 1, 2, 2, 3, 3, 0, &
                                                         4, 5, 5, 6, 6, 7, 7, 4, &
                                                         0, 4, 1, 5, 2, 6, 3, 7], [2, 12])

contains
   !--- Host Drivers (FUNDAL alloc / prefix-sum / two-pass GPU launch / free) ------------------------------------------

   subroutine extract_grid_gpu_mc(field, lo, spacing, level, v_out, n_out, s_out, n_tris, has_col, color_field, &
                                  ran_on_gpu)
   !< Two-pass atomic-free FUNDAL GPU Marching Cubes on uniform 3D grid `field(nx, ny, nz)`.
   real(R8P),              intent(in)           :: field(:,:,:)
   real(R8P),              intent(in)           :: lo(3), spacing(3), level
   real(R4P), allocatable, intent(out)          :: v_out(:,:,:)  !< Triangle vertices `(3, 3, n_tris)`.
   real(R4P), allocatable, intent(out)          :: n_out(:,:,:)  !< Vertex normals `(3, 3, n_tris)`.
   real(R4P), allocatable, intent(out)          :: s_out(:,:)    !< Vertex scalars `(3, n_tris)` if `has_col`.
   integer(I4P),           intent(out)          :: n_tris
   logical,                intent(in)           :: has_col
   real(R8P),              intent(in), optional :: color_field(:,:,:)
   logical,                intent(out)          :: ran_on_gpu

   integer(I4P) :: nx, ny, nz, cx, cy, cz, ncells, i, j, k, c, n_act, it, cnt, ierr, off
   real(R4P),    allocatable, target :: f4(:,:,:), c4(:,:,:)
   integer(I4P), allocatable, target :: cell_cnt(:), act_ijk(:,:), act_off(:)
   integer(I4P),              target :: tri_cnt_h(256), tri_tab_h(13, 256), voff_h(3, 8), edge_h(2, 12)
   real(R4P),    allocatable, target :: vh(:,:,:), nh(:,:,:), sh(:,:)
   real(R4P),    pointer :: f_dev(:,:,:) => null(), c_dev(:,:,:) => null()
   real(R4P),    pointer :: v_dev(:,:,:) => null(), n_dev(:,:,:) => null(), s_dev(:,:) => null()
   integer(I4P), pointer :: cnt_dev(:) => null(), tcnt_dev(:) => null(), ttab_dev(:,:) => null()
   integer(I4P), pointer :: voff_dev(:,:) => null(), edge_dev(:,:) => null()
   integer(I4P), pointer :: aijk_dev(:,:) => null(), aoff_dev(:) => null()

   n_tris = 0_I4P
   ran_on_gpu = .false.
   if (.not. gpu_is_available()) return
   nx = size(field, 1, kind=I4P) ; ny = size(field, 2, kind=I4P) ; nz = size(field, 3, kind=I4P)
   if (nx < 2_I4P .or. ny < 2_I4P .or. nz < 2_I4P) return
   call gpu_init()

   cx = nx - 1_I4P ; cy = ny - 1_I4P ; cz = nz - 1_I4P
   ncells = cx * cy * cz

   ! Precompute 256-entry triangle count table from TRIANGLE_TABLE
   tri_tab_h = TRIANGLE_TABLE
   voff_h = VERTEX_OFFSET
   edge_h = MC_EDGE_LUT
   do c = 1_I4P, 256_I4P
      cnt = 0_I4P
      do it = 0_I4P, 3_I4P
         if (tri_tab_h(3_I4P * it + 1_I4P, c) < 0_I4P) exit
         cnt = cnt + 1_I4P
      enddo
      tri_cnt_h(c) = cnt
   enddo

   allocate(f4(nx, ny, nz), cell_cnt(ncells))
   f4 = real(field, R4P)
   if (has_col .and. present(color_field)) then
      allocate(c4(nx, ny, nz))
      c4 = real(color_field, R4P)
   else
      allocate(c4(1, 1, 1))
      c4 = 0.0_R4P
   endif

   call dev_alloc(fptr_dev=f_dev,    ubounds=[nx, ny, nz], ierr=ierr, label='mc_f')
   call dev_alloc(fptr_dev=cnt_dev,  ubounds=[ncells],     ierr=ierr, label='mc_cnt')
   call dev_alloc(fptr_dev=tcnt_dev, ubounds=[256_I4P],    ierr=ierr, label='mc_tcnt')
   if (ierr /= 0_I4P) goto 900
   call dev_memcpy_to_device(dst=f_dev,    src=f4,        ierr=ierr)
   call dev_memcpy_to_device(dst=tcnt_dev, src=tri_cnt_h, ierr=ierr)

   ! Pass 1: atomic-free cell triangle count on GPU
   call mc_count_cells_dev(nx, ny, nz, cx, cy, cz, ncells, f_dev, tcnt_dev, cnt_dev, real(level, R4P))
   call gpu_sync()
   call dev_memcpy_from_device(dst=cell_cnt, src=cnt_dev, ierr=ierr)

   ! Exclusive prefix sum + compact active cell list
   n_act = 0_I4P ; n_tris = 0_I4P
   do c = 1_I4P, ncells
      if (cell_cnt(c) > 0_I4P) then
         n_act = n_act + 1_I4P
         n_tris = n_tris + cell_cnt(c)
      endif
   enddo

   if (n_tris == 0_I4P) then
      allocate(v_out(3, 3, 0), n_out(3, 3, 0), s_out(3, 0))
      ran_on_gpu = .true.
      goto 900
   endif

   allocate(act_ijk(3, n_act), act_off(n_act))
   n_act = 0_I4P ; off = 0_I4P ; c = 0_I4P
   do k = 1_I4P, cz
      do j = 1_I4P, cy
         do i = 1_I4P, cx
            c = c + 1_I4P
            if (cell_cnt(c) > 0_I4P) then
               n_act = n_act + 1_I4P
               act_ijk(1, n_act) = i ; act_ijk(2, n_act) = j ; act_ijk(3, n_act) = k
               act_off(n_act) = off
               off = off + cell_cnt(c)
            endif
         enddo
      enddo
   enddo

   call dev_alloc(fptr_dev=c_dev,    ubounds=[size(c4, 1, I4P), size(c4, 2, I4P), size(c4, 3, I4P)], ierr=ierr, label='mc_col')
   call dev_alloc(fptr_dev=ttab_dev, ubounds=[13_I4P, 256_I4P], ierr=ierr, label='mc_ttab')
   call dev_alloc(fptr_dev=voff_dev, ubounds=[3_I4P, 8_I4P],    ierr=ierr, label='mc_voff')
   call dev_alloc(fptr_dev=edge_dev, ubounds=[2_I4P, 12_I4P],   ierr=ierr, label='mc_edge')
   call dev_alloc(fptr_dev=aijk_dev, ubounds=[3_I4P, n_act],    ierr=ierr, label='mc_aijk')
   call dev_alloc(fptr_dev=aoff_dev, ubounds=[n_act],           ierr=ierr, label='mc_aoff')
   call dev_alloc(fptr_dev=v_dev,    ubounds=[3_I4P, 3_I4P, n_tris], ierr=ierr, label='mc_v')
   call dev_alloc(fptr_dev=n_dev,    ubounds=[3_I4P, 3_I4P, n_tris], ierr=ierr, label='mc_n')
   call dev_alloc(fptr_dev=s_dev,    ubounds=[3_I4P, max(merge(n_tris, 1_I4P, has_col), 1_I4P)], ierr=ierr, label='mc_s')
   if (ierr /= 0_I4P) goto 900

   call dev_memcpy_to_device(dst=c_dev,    src=c4,        ierr=ierr)
   call dev_memcpy_to_device(dst=ttab_dev, src=tri_tab_h, ierr=ierr)
   call dev_memcpy_to_device(dst=voff_dev, src=voff_h,    ierr=ierr)
   call dev_memcpy_to_device(dst=edge_dev, src=edge_h,    ierr=ierr)
   call dev_memcpy_to_device(dst=aijk_dev, src=act_ijk,   ierr=ierr)
   call dev_memcpy_to_device(dst=aoff_dev, src=act_off,   ierr=ierr)

   ! Pass 2: atomic-free triangle emission on GPU over compact active cells
   call mc_emit_tris_dev(nx, ny, nz, n_act, n_tris, size(c4, 1, I4P), size(c4, 2, I4P), size(c4, 3, I4P), &
                         size(s_dev, 2, I4P), f_dev, c_dev, ttab_dev, voff_dev, edge_dev, aijk_dev, aoff_dev, &
                         v_dev, n_dev, s_dev, &
                         real(lo(1), R4P), real(lo(2), R4P), real(lo(3), R4P), &
                         real(spacing(1), R4P), real(spacing(2), R4P), real(spacing(3), R4P), &
                         real(level, R4P), merge(1_I4P, 0_I4P, has_col))
   call gpu_sync()

   allocate(vh(3, 3, n_tris), nh(3, 3, n_tris))
   call dev_memcpy_from_device(dst=vh, src=v_dev, ierr=ierr)
   call dev_memcpy_from_device(dst=nh, src=n_dev, ierr=ierr)
   call move_alloc(vh, v_out)
   call move_alloc(nh, n_out)
   if (has_col) then
      allocate(sh(3, n_tris))
      call dev_memcpy_from_device(dst=sh, src=s_dev, ierr=ierr)
      call move_alloc(sh, s_out)
   else
      allocate(s_out(3, 0))
   endif
   ran_on_gpu = .true.

900 continue
   if (associated(f_dev))    call dev_free(f_dev, mydev)
   if (associated(c_dev))    call dev_free(c_dev, mydev)
   if (associated(cnt_dev))  call dev_free(cnt_dev, mydev)
   if (associated(tcnt_dev)) call dev_free(tcnt_dev, mydev)
   if (associated(ttab_dev)) call dev_free(ttab_dev, mydev)
   if (associated(voff_dev)) call dev_free(voff_dev, mydev)
   if (associated(edge_dev)) call dev_free(edge_dev, mydev)
   if (associated(aijk_dev)) call dev_free(aijk_dev, mydev)
   if (associated(aoff_dev)) call dev_free(aoff_dev, mydev)
   if (associated(v_dev))    call dev_free(v_dev, mydev)
   if (associated(n_dev))    call dev_free(n_dev, mydev)
   if (associated(s_dev))    call dev_free(s_dev, mydev)
   endsubroutine extract_grid_gpu_mc

   subroutine extract_tets_gpu_mt(pts, tet_conn, fvals, gx, gy, gz, level, v_out, n_out, s_out, n_tris, &
                                  has_col, cvals, ran_on_gpu)
   !< Two-pass atomic-free FUNDAL GPU Marching Tetrahedra over `n_tets` tetrahedra.
   real(R8P),              intent(in)           :: pts(:,:)      !< Node coordinates `(3, n_pts)`.
   integer(I4P),           intent(in)           :: tet_conn(:,:) !< 1-based tet vertex IDs `(4, n_tets)`.
   real(R8P),              intent(in)           :: fvals(:), gx(:), gy(:), gz(:)
   real(R8P),              intent(in)           :: level
   real(R4P), allocatable, intent(out)          :: v_out(:,:,:), n_out(:,:,:), s_out(:,:)
   integer(I4P),           intent(out)          :: n_tris
   logical,                intent(in)           :: has_col
   real(R8P),              intent(in), optional :: cvals(:)
   logical,                intent(out)          :: ran_on_gpu

   integer(I4P) :: n_pts, n_tets, t, n_act, off, ierr
   real(R4P),    allocatable, target :: p4(:,:), f4(:), g4(:,:), c4(:)
   integer(I4P), allocatable, target :: conn_h(:,:), tcnt_h(:), act_t(:), act_off(:)
   real(R4P),    allocatable, target :: vh(:,:,:), nh(:,:,:), sh(:,:)
   real(R4P),    pointer :: p_dev(:,:) => null(), f_dev(:) => null(), g_dev(:,:) => null(), c_dev(:) => null()
   integer(I4P), pointer :: conn_dev(:,:) => null(), tcnt_dev(:) => null(), at_dev(:) => null(), aoff_dev(:) => null()
   real(R4P),    pointer :: v_dev(:,:,:) => null(), n_dev(:,:,:) => null(), s_dev(:,:) => null()

   n_tris = 0_I4P ; ran_on_gpu = .false.
   if (.not. gpu_is_available()) return
   n_pts  = size(pts, 2, kind=I4P)
   n_tets = size(tet_conn, 2, kind=I4P)
   if (n_pts < 4_I4P .or. n_tets < 1_I4P) return
   call gpu_init()

   allocate(p4(3, n_pts), f4(n_pts), g4(3, n_pts), conn_h(4, n_tets), tcnt_h(n_tets))
   p4 = real(pts, R4P) ; f4 = real(fvals, R4P)
   g4(1, :) = real(gx, R4P) ; g4(2, :) = real(gy, R4P) ; g4(3, :) = real(gz, R4P)
   conn_h = tet_conn
   if (has_col .and. present(cvals)) then
      allocate(c4(n_pts)) ; c4 = real(cvals, R4P)
   else
      allocate(c4(1)) ; c4 = 0.0_R4P
   endif

   call dev_alloc(fptr_dev=f_dev,    ubounds=[n_pts],          ierr=ierr, label='mt_f')
   call dev_alloc(fptr_dev=conn_dev, ubounds=[4_I4P, n_tets],  ierr=ierr, label='mt_conn')
   call dev_alloc(fptr_dev=tcnt_dev, ubounds=[n_tets],         ierr=ierr, label='mt_cnt')
   if (ierr /= 0_I4P) goto 910
   call dev_memcpy_to_device(dst=f_dev,    src=f4,     ierr=ierr)
   call dev_memcpy_to_device(dst=conn_dev, src=conn_h, ierr=ierr)

   ! Pass 1: atomic-free tet triangle count on GPU
   call mt_count_tets_dev(n_pts, n_tets, f_dev, conn_dev, tcnt_dev, real(level, R4P))
   call gpu_sync()
   call dev_memcpy_from_device(dst=tcnt_h, src=tcnt_dev, ierr=ierr)

   n_act = 0_I4P ; n_tris = 0_I4P
   do t = 1_I4P, n_tets
      if (tcnt_h(t) > 0_I4P) then
         n_act = n_act + 1_I4P
         n_tris = n_tris + tcnt_h(t)
      endif
   enddo
   if (n_tris == 0_I4P) then
      allocate(v_out(3, 3, 0), n_out(3, 3, 0), s_out(3, 0))
      ran_on_gpu = .true.
      goto 910
   endif

   allocate(act_t(n_act), act_off(n_act))
   n_act = 0_I4P ; off = 0_I4P
   do t = 1_I4P, n_tets
      if (tcnt_h(t) > 0_I4P) then
         n_act = n_act + 1_I4P
         act_t(n_act) = t
         act_off(n_act) = off
         off = off + tcnt_h(t)
      endif
   enddo

   call dev_alloc(fptr_dev=p_dev,    ubounds=[3_I4P, n_pts],          ierr=ierr, label='mt_p')
   call dev_alloc(fptr_dev=g_dev,    ubounds=[3_I4P, n_pts],          ierr=ierr, label='mt_g')
   call dev_alloc(fptr_dev=c_dev,    ubounds=[size(c4, kind=I4P)],    ierr=ierr, label='mt_c')
   call dev_alloc(fptr_dev=at_dev,   ubounds=[n_act],                 ierr=ierr, label='mt_at')
   call dev_alloc(fptr_dev=aoff_dev, ubounds=[n_act],                 ierr=ierr, label='mt_aoff')
   call dev_alloc(fptr_dev=v_dev,    ubounds=[3_I4P, 3_I4P, n_tris],  ierr=ierr, label='mt_v')
   call dev_alloc(fptr_dev=n_dev,    ubounds=[3_I4P, 3_I4P, n_tris],  ierr=ierr, label='mt_n')
   call dev_alloc(fptr_dev=s_dev,    ubounds=[3_I4P, max(merge(n_tris, 1_I4P, has_col), 1_I4P)], ierr=ierr, label='mt_s')
   if (ierr /= 0_I4P) goto 910

   call dev_memcpy_to_device(dst=p_dev,    src=p4,      ierr=ierr)
   call dev_memcpy_to_device(dst=g_dev,    src=g4,      ierr=ierr)
   call dev_memcpy_to_device(dst=c_dev,    src=c4,      ierr=ierr)
   call dev_memcpy_to_device(dst=at_dev,   src=act_t,   ierr=ierr)
   call dev_memcpy_to_device(dst=aoff_dev, src=act_off, ierr=ierr)

   ! Pass 2: atomic-free tet triangle emission on GPU
   call mt_emit_tris_dev(n_pts, n_tets, n_act, n_tris, size(c4, kind=I4P), size(s_dev, 2, kind=I4P), &
                         p_dev, f_dev, g_dev, c_dev, conn_dev, at_dev, aoff_dev, v_dev, n_dev, s_dev, &
                         real(level, R4P), merge(1_I4P, 0_I4P, has_col))
   call gpu_sync()

   allocate(vh(3, 3, n_tris), nh(3, 3, n_tris))
   call dev_memcpy_from_device(dst=vh, src=v_dev, ierr=ierr)
   call dev_memcpy_from_device(dst=nh, src=n_dev, ierr=ierr)
   call move_alloc(vh, v_out)
   call move_alloc(nh, n_out)
   if (has_col) then
      allocate(sh(3, n_tris))
      call dev_memcpy_from_device(dst=sh, src=s_dev, ierr=ierr)
      call move_alloc(sh, s_out)
   else
      allocate(s_out(3, 0))
   endif
   ran_on_gpu = .true.

910 continue
   if (associated(p_dev))    call dev_free(p_dev, mydev)
   if (associated(f_dev))    call dev_free(f_dev, mydev)
   if (associated(g_dev))    call dev_free(g_dev, mydev)
   if (associated(c_dev))    call dev_free(c_dev, mydev)
   if (associated(conn_dev)) call dev_free(conn_dev, mydev)
   if (associated(tcnt_dev)) call dev_free(tcnt_dev, mydev)
   if (associated(at_dev))   call dev_free(at_dev, mydev)
   if (associated(aoff_dev)) call dev_free(aoff_dev, mydev)
   if (associated(v_dev))    call dev_free(v_dev, mydev)
   if (associated(n_dev))    call dev_free(n_dev, mydev)
   if (associated(s_dev))    call dev_free(s_dev, mydev)
   endsubroutine extract_tets_gpu_mt

   !--- FUNDAL Device Kernels (Module-Level, Explicit-Shape Dummies, FP32, Atomic-Free) --------------------------------

   subroutine mc_count_cells_dev(nx, ny, nz, cx, cy, cz, ncells, f_dev, tri_cnt_dev, cell_cnt_dev, level)
   !< Pass 1 GPU kernel: classify every cube `(i,j,k)` and write exact triangle count `0..4`.
   integer(I4P), intent(in)  :: nx, ny, nz, cx, cy, cz, ncells
   real(R4P),    intent(in)  :: f_dev(nx, ny, nz)
   integer(I4P), intent(in)  :: tri_cnt_dev(256)
   integer(I4P), intent(out) :: cell_cnt_dev(ncells)
   real(R4P),    intent(in)  :: level
   integer(I4P)              :: i, j, k, c, flags

   !$acc parallel loop independent gang vector collapse(3) DEVICEVAR(f_dev, tri_cnt_dev, cell_cnt_dev)
   !$omp OMPLOOP collapse(3) private(c, flags) DEVICEPTR(f_dev, tri_cnt_dev, cell_cnt_dev)
   do k = 1_I4P, cz
      do j = 1_I4P, cy
         do i = 1_I4P, cx
            flags = 0_I4P
            if (f_dev(i,         j,         k        ) < level) flags = ior(flags,   1_I4P)
            if (f_dev(i + 1_I4P, j,         k        ) < level) flags = ior(flags,   2_I4P)
            if (f_dev(i + 1_I4P, j + 1_I4P, k        ) < level) flags = ior(flags,   4_I4P)
            if (f_dev(i,         j + 1_I4P, k        ) < level) flags = ior(flags,   8_I4P)
            if (f_dev(i,         j,         k + 1_I4P) < level) flags = ior(flags,  16_I4P)
            if (f_dev(i + 1_I4P, j,         k + 1_I4P) < level) flags = ior(flags,  32_I4P)
            if (f_dev(i + 1_I4P, j + 1_I4P, k + 1_I4P) < level) flags = ior(flags,  64_I4P)
            if (f_dev(i,         j + 1_I4P, k + 1_I4P) < level) flags = ior(flags, 128_I4P)
            c = ((k - 1_I4P) * cy + (j - 1_I4P)) * cx + i
            cell_cnt_dev(c) = tri_cnt_dev(flags + 1_I4P)
         enddo
      enddo
   enddo
   endsubroutine mc_count_cells_dev

   subroutine mc_emit_tris_dev(nx, ny, nz, n_act, n_tris, cnx, cny, cnz, ns_out, &
                               f_dev, c_dev, ttab_dev, voff_dev, edge_dev, act_ijk_dev, act_off_dev, &
                               v_out_dev, n_out_dev, s_out_dev, lo1, lo2, lo3, sp1, sp2, sp3, level, has_col_i)
   !< Pass 2 GPU kernel: emit exact Marching Cubes triangles with smooth gradient normals and optional scalar coloring.
   integer(I4P), intent(in)  :: nx, ny, nz, n_act, n_tris, cnx, cny, cnz, ns_out, has_col_i
   real(R4P),    intent(in)  :: f_dev(nx, ny, nz), c_dev(cnx, cny, cnz)
   integer(I4P), intent(in)  :: ttab_dev(13, 256), voff_dev(3, 8), edge_dev(2, 12)
   integer(I4P), intent(in)  :: act_ijk_dev(3, n_act), act_off_dev(n_act)
   real(R4P),    intent(out) :: v_out_dev(3, 3, n_tris), n_out_dev(3, 3, n_tris), s_out_dev(3, ns_out)
   real(R4P),    intent(in)  :: lo1, lo2, lo3, sp1, sp2, sp3, level

   integer(I4P) :: a, i, j, k, flags, it, tid, vc, e, c1, c2, ia, ja, ka, ib, jb, kb
   integer(I4P) :: im, ip, jm, jp, km, kp
   real(R4P)    :: fa, fb, denom, tpar, inv_dx, inv_dy, inv_dz
   real(R4P)    :: gxa, gya, gza, gxb, gyb, gzb, gnx, gny, gnz, gnrm
   real(R4P)    :: px1, py1, pz1, px2, py2, pz2, px3, py3, pz3
   real(R4P)    :: nx1, ny1, nz1, nx2, ny2, nz2, nx3, ny3, nz3, s1, s2, s3, sc_v
   real(R4P)    :: e1x, e1y, e1z, e2x, e2y, e2z, fnx, fny, fnz, navx, navy, navz, tmp

   inv_dx = 1.0_R4P / max(sp1, 1.0e-20_R4P)
   inv_dy = 1.0_R4P / max(sp2, 1.0e-20_R4P)
   inv_dz = 1.0_R4P / max(sp3, 1.0e-20_R4P)

   !$acc parallel loop independent gang vector &
   !$acc DEVICEVAR(f_dev, c_dev, ttab_dev, voff_dev, edge_dev, act_ijk_dev, act_off_dev, v_out_dev, n_out_dev, s_out_dev)
   !$omp OMPLOOP &
   !$omp private(i, j, k, flags, it, tid, vc, e, c1, c2, ia, ja, ka, ib, jb, kb, im, ip, jm, jp, km, kp, &
   !$omp         fa, fb, denom, tpar, gxa, gya, gza, gxb, gyb, gzb, gnx, gny, gnz, gnrm, &
   !$omp         px1, py1, pz1, px2, py2, pz2, px3, py3, pz3, &
   !$omp         nx1, ny1, nz1, nx2, ny2, nz2, nx3, ny3, nz3, s1, s2, s3, sc_v, &
   !$omp         e1x, e1y, e1z, e2x, e2y, e2z, fnx, fny, fnz, navx, navy, navz, tmp) &
   !$omp DEVICEPTR(f_dev, c_dev, ttab_dev, voff_dev, edge_dev, act_ijk_dev, act_off_dev, v_out_dev, n_out_dev, s_out_dev)
   do a = 1_I4P, n_act
      i = act_ijk_dev(1, a) ; j = act_ijk_dev(2, a) ; k = act_ijk_dev(3, a)
      flags = 0_I4P
      if (f_dev(i,         j,         k        ) < level) flags = ior(flags,   1_I4P)
      if (f_dev(i + 1_I4P, j,         k        ) < level) flags = ior(flags,   2_I4P)
      if (f_dev(i + 1_I4P, j + 1_I4P, k        ) < level) flags = ior(flags,   4_I4P)
      if (f_dev(i,         j + 1_I4P, k        ) < level) flags = ior(flags,   8_I4P)
      if (f_dev(i,         j,         k + 1_I4P) < level) flags = ior(flags,  16_I4P)
      if (f_dev(i + 1_I4P, j,         k + 1_I4P) < level) flags = ior(flags,  32_I4P)
      if (f_dev(i + 1_I4P, j + 1_I4P, k + 1_I4P) < level) flags = ior(flags,  64_I4P)
      if (f_dev(i,         j + 1_I4P, k + 1_I4P) < level) flags = ior(flags, 128_I4P)

      do it = 0_I4P, 3_I4P
         if (ttab_dev(3_I4P * it + 1_I4P, flags + 1_I4P) < 0_I4P) exit
         tid = act_off_dev(a) + it + 1_I4P
         px1 = 0.0_R4P ; py1 = 0.0_R4P ; pz1 = 0.0_R4P
         px2 = 0.0_R4P ; py2 = 0.0_R4P ; pz2 = 0.0_R4P
         px3 = 0.0_R4P ; py3 = 0.0_R4P ; pz3 = 0.0_R4P
         nx1 = 0.0_R4P ; ny1 = 0.0_R4P ; nz1 = 0.0_R4P
         nx2 = 0.0_R4P ; ny2 = 0.0_R4P ; nz2 = 0.0_R4P
         nx3 = 0.0_R4P ; ny3 = 0.0_R4P ; nz3 = 0.0_R4P
         s1 = 0.0_R4P ; s2 = 0.0_R4P ; s3 = 0.0_R4P

         do vc = 1_I4P, 3_I4P
            e = ttab_dev(3_I4P * it + vc, flags + 1_I4P) + 1_I4P
            c1 = edge_dev(1, e) + 1_I4P
            c2 = edge_dev(2, e) + 1_I4P
            ia = i + voff_dev(1, c1) ; ja = j + voff_dev(2, c1) ; ka = k + voff_dev(3, c1)
            ib = i + voff_dev(1, c2) ; jb = j + voff_dev(2, c2) ; kb = k + voff_dev(3, c2)
            fa = f_dev(ia, ja, ka) ; fb = f_dev(ib, jb, kb)
            denom = fb - fa
            if (abs(denom) <= 1.0e-20_R4P) then
               tpar = 0.5_R4P
            else
               tpar = min(1.0_R4P, max(0.0_R4P, (level - fa) / denom))
            endif

            ! Central-difference gradient at corner A
            im = max(1_I4P, ia - 1_I4P) ; ip = min(nx, ia + 1_I4P)
            jm = max(1_I4P, ja - 1_I4P) ; jp = min(ny, ja + 1_I4P)
            km = max(1_I4P, ka - 1_I4P) ; kp = min(nz, ka + 1_I4P)
            gxa = (f_dev(ip, ja, ka) - f_dev(im, ja, ka)) * inv_dx / real(max(ip - im, 1_I4P), R4P)
            gya = (f_dev(ia, jp, ka) - f_dev(ia, jm, ka)) * inv_dy / real(max(jp - jm, 1_I4P), R4P)
            gza = (f_dev(ia, ja, kp) - f_dev(ia, ja, km)) * inv_dz / real(max(kp - km, 1_I4P), R4P)

            ! Central-difference gradient at corner B
            im = max(1_I4P, ib - 1_I4P) ; ip = min(nx, ib + 1_I4P)
            jm = max(1_I4P, jb - 1_I4P) ; jp = min(ny, jb + 1_I4P)
            km = max(1_I4P, kb - 1_I4P) ; kp = min(nz, kb + 1_I4P)
            gxb = (f_dev(ip, jb, kb) - f_dev(im, jb, kb)) * inv_dx / real(max(ip - im, 1_I4P), R4P)
            gyb = (f_dev(ib, jp, kb) - f_dev(ib, jm, kb)) * inv_dy / real(max(jp - jm, 1_I4P), R4P)
            gzb = (f_dev(ib, jb, kp) - f_dev(ib, jb, km)) * inv_dz / real(max(kp - km, 1_I4P), R4P)

            gnx = -(gxa + tpar * (gxb - gxa))
            gny = -(gya + tpar * (gyb - gya))
            gnz = -(gza + tpar * (gzb - gza))
            gnrm = sqrt(gnx * gnx + gny * gny + gnz * gnz)
            if (gnrm > 1.0e-20_R4P) then
               gnx = gnx / gnrm ; gny = gny / gnrm ; gnz = gnz / gnrm
            else
               gnx = 0.0_R4P ; gny = 0.0_R4P ; gnz = 0.0_R4P
            endif

            sc_v = 0.0_R4P
            if (has_col_i /= 0_I4P) sc_v = c_dev(ia, ja, ka) + tpar * (c_dev(ib, jb, kb) - c_dev(ia, ja, ka))

            if (vc == 1_I4P) then
               px1 = lo1 + (real(ia - 1_I4P, R4P) + tpar * real(ib - ia, R4P)) * sp1
               py1 = lo2 + (real(ja - 1_I4P, R4P) + tpar * real(jb - ja, R4P)) * sp2
               pz1 = lo3 + (real(ka - 1_I4P, R4P) + tpar * real(kb - ka, R4P)) * sp3
               nx1 = gnx ; ny1 = gny ; nz1 = gnz ; s1 = sc_v
            elseif (vc == 2_I4P) then
               px2 = lo1 + (real(ia - 1_I4P, R4P) + tpar * real(ib - ia, R4P)) * sp1
               py2 = lo2 + (real(ja - 1_I4P, R4P) + tpar * real(jb - ja, R4P)) * sp2
               pz2 = lo3 + (real(ka - 1_I4P, R4P) + tpar * real(kb - ka, R4P)) * sp3
               nx2 = gnx ; ny2 = gny ; nz2 = gnz ; s2 = sc_v
            else
               px3 = lo1 + (real(ia - 1_I4P, R4P) + tpar * real(ib - ia, R4P)) * sp1
               py3 = lo2 + (real(ja - 1_I4P, R4P) + tpar * real(jb - ja, R4P)) * sp2
               pz3 = lo3 + (real(ka - 1_I4P, R4P) + tpar * real(kb - ka, R4P)) * sp3
               nx3 = gnx ; ny3 = gny ; nz3 = gnz ; s3 = sc_v
            endif
         enddo

         ! Orient winding to match average gradient normal
         e1x = px2 - px1 ; e1y = py2 - py1 ; e1z = pz2 - pz1
         e2x = px3 - px1 ; e2y = py3 - py1 ; e2z = pz3 - pz1
         fnx = e1y * e2z - e1z * e2y
         fny = e1z * e2x - e1x * e2z
         fnz = e1x * e2y - e1y * e2x
         navx = nx1 + nx2 + nx3 ; navy = ny1 + ny2 + ny3 ; navz = nz1 + nz2 + nz3
         if (fnx * navx + fny * navy + fnz * navz < 0.0_R4P) then
            tmp = px2 ; px2 = px3 ; px3 = tmp
            tmp = py2 ; py2 = py3 ; py3 = tmp
            tmp = pz2 ; pz2 = pz3 ; pz3 = tmp
            tmp = nx2 ; nx2 = nx3 ; nx3 = tmp
            tmp = ny2 ; ny2 = ny3 ; ny3 = tmp
            tmp = nz2 ; nz2 = nz3 ; nz3 = tmp
            tmp = s2  ; s2  = s3  ; s3  = tmp
         endif

         v_out_dev(1, 1, tid) = px1 ; v_out_dev(2, 1, tid) = py1 ; v_out_dev(3, 1, tid) = pz1
         v_out_dev(1, 2, tid) = px2 ; v_out_dev(2, 2, tid) = py2 ; v_out_dev(3, 2, tid) = pz2
         v_out_dev(1, 3, tid) = px3 ; v_out_dev(2, 3, tid) = py3 ; v_out_dev(3, 3, tid) = pz3
         n_out_dev(1, 1, tid) = nx1 ; n_out_dev(2, 1, tid) = ny1 ; n_out_dev(3, 1, tid) = nz1
         n_out_dev(1, 2, tid) = nx2 ; n_out_dev(2, 2, tid) = ny2 ; n_out_dev(3, 2, tid) = nz2
         n_out_dev(1, 3, tid) = nx3 ; n_out_dev(2, 3, tid) = ny3 ; n_out_dev(3, 3, tid) = nz3
         if (has_col_i /= 0_I4P) then
            s_out_dev(1, tid) = s1 ; s_out_dev(2, tid) = s2 ; s_out_dev(3, tid) = s3
         endif
      enddo
   enddo
   endsubroutine mc_emit_tris_dev

   subroutine mt_count_tets_dev(n_pts, n_tets, f_dev, conn_dev, tcnt_dev, level)
   !< Pass 1 GPU kernel: classify every tetrahedron and write triangle count (`0`, `1`, or `2`).
   integer(I4P), intent(in)  :: n_pts, n_tets
   real(R4P),    intent(in)  :: f_dev(n_pts)
   integer(I4P), intent(in)  :: conn_dev(4, n_tets)
   integer(I4P), intent(out) :: tcnt_dev(n_tets)
   real(R4P),    intent(in)  :: level
   integer(I4P)              :: t, n_in

   !$acc parallel loop independent gang vector DEVICEVAR(f_dev, conn_dev, tcnt_dev)
   !$omp OMPLOOP private(n_in) DEVICEPTR(f_dev, conn_dev, tcnt_dev)
   do t = 1_I4P, n_tets
      n_in = 0_I4P
      if (f_dev(conn_dev(1, t)) < level) n_in = n_in + 1_I4P
      if (f_dev(conn_dev(2, t)) < level) n_in = n_in + 1_I4P
      if (f_dev(conn_dev(3, t)) < level) n_in = n_in + 1_I4P
      if (f_dev(conn_dev(4, t)) < level) n_in = n_in + 1_I4P
      if (n_in == 1_I4P .or. n_in == 3_I4P) then
         tcnt_dev(t) = 1_I4P
      elseif (n_in == 2_I4P) then
         tcnt_dev(t) = 2_I4P
      else
         tcnt_dev(t) = 0_I4P
      endif
   enddo
   endsubroutine mt_count_tets_dev

   subroutine mt_emit_tris_dev(n_pts, n_tets, n_act, n_tris, nc_in, ns_out, &
                               p_dev, f_dev, g_dev, c_dev, conn_dev, act_t_dev, act_off_dev, &
                               v_out_dev, n_out_dev, s_out_dev, level, has_col_i)
   !< Pass 2 GPU kernel: emit exact Marching Tetrahedra triangles with interpolated WLS nodal gradient normals.
   integer(I4P), intent(in)  :: n_pts, n_tets, n_act, n_tris, nc_in, ns_out, has_col_i
   real(R4P),    intent(in)  :: p_dev(3, n_pts), f_dev(n_pts), g_dev(3, n_pts), c_dev(nc_in)
   integer(I4P), intent(in)  :: conn_dev(4, n_tets), act_t_dev(n_act), act_off_dev(n_act)
   real(R4P),    intent(out) :: v_out_dev(3, 3, n_tris), n_out_dev(3, 3, n_tris), s_out_dev(3, ns_out)
   real(R4P),    intent(in)  :: level

   integer(I4P) :: a, t, k, n_in, n_out, tid, ia, ib, i1, i2, i3, i4, o1, o2, o3, o4
   integer(I4P) :: p1a, p1b, p2a, p2b, p3a, p3b, p4a, p4b
   real(R4P)    :: fa, fb, den, tp, gnrm
   real(R4P)    :: qx1, qy1, qz1, qx2, qy2, qz2, qx3, qy3, qz3, qx4, qy4, qz4
   real(R4P)    :: nx1, ny1, nz1, nx2, ny2, nz2, nx3, ny3, nz3, nx4, ny4, nz4
   real(R4P)    :: sc1, sc2, sc3, sc4, e1x, e1y, e1z, e2x, e2y, e2z, fnx, fny, fnz, navx, navy, navz, tmp

   !$acc parallel loop independent gang vector &
   !$acc DEVICEVAR(p_dev, f_dev, g_dev, c_dev, conn_dev, act_t_dev, act_off_dev, v_out_dev, n_out_dev, s_out_dev)
   !$omp OMPLOOP &
   !$omp private(t, k, n_in, n_out, tid, ia, ib, i1, i2, i3, i4, o1, o2, o3, o4, &
   !$omp         p1a, p1b, p2a, p2b, p3a, p3b, p4a, p4b, fa, fb, den, tp, gnrm, &
   !$omp         qx1, qy1, qz1, qx2, qy2, qz2, qx3, qy3, qz3, qx4, qy4, qz4, &
   !$omp         nx1, ny1, nz1, nx2, ny2, nz2, nx3, ny3, nz3, nx4, ny4, nz4, &
   !$omp         sc1, sc2, sc3, sc4, e1x, e1y, e1z, e2x, e2y, e2z, fnx, fny, fnz, navx, navy, navz, tmp) &
   !$omp DEVICEPTR(p_dev, f_dev, g_dev, c_dev, conn_dev, act_t_dev, act_off_dev, v_out_dev, n_out_dev, s_out_dev)
   do a = 1_I4P, n_act
      t = act_t_dev(a)
      tid = act_off_dev(a) + 1_I4P
      n_in = 0_I4P ; n_out = 0_I4P
      i1 = 0_I4P ; i2 = 0_I4P ; i3 = 0_I4P ; i4 = 0_I4P
      o1 = 0_I4P ; o2 = 0_I4P ; o3 = 0_I4P ; o4 = 0_I4P
      do k = 1_I4P, 4_I4P
         ia = conn_dev(k, t)
         if (f_dev(ia) < level) then
            n_in = n_in + 1_I4P
            if (n_in == 1_I4P) then ; i1 = ia
            elseif (n_in == 2_I4P) then ; i2 = ia
            elseif (n_in == 3_I4P) then ; i3 = ia
            else ; i4 = ia ; endif
         else
            n_out = n_out + 1_I4P
            if (n_out == 1_I4P) then ; o1 = ia
            elseif (n_out == 2_I4P) then ; o2 = ia
            elseif (n_out == 3_I4P) then ; o3 = ia
            else ; o4 = ia ; endif
         endif
      enddo

      if (n_in == 1_I4P .or. n_in == 3_I4P) then
         if (n_in == 1_I4P) then
            p1a = i1 ; p1b = o1 ; p2a = i1 ; p2b = o2 ; p3a = i1 ; p3b = o3
         else
            p1a = o1 ; p1b = i1 ; p2a = o1 ; p2b = i2 ; p3a = o1 ; p3b = i3
         endif

         fa = f_dev(p1a) ; fb = f_dev(p1b) ; den = fb - fa
         tp = merge(0.5_R4P, min(1.0_R4P, max(0.0_R4P, (level - fa) / merge(den, 1.0_R4P, abs(den) > 1.0e-20_R4P))), &
                    abs(den) <= 1.0e-20_R4P)
         qx1 = p_dev(1, p1a) + tp * (p_dev(1, p1b) - p_dev(1, p1a))
         qy1 = p_dev(2, p1a) + tp * (p_dev(2, p1b) - p_dev(2, p1a))
         qz1 = p_dev(3, p1a) + tp * (p_dev(3, p1b) - p_dev(3, p1a))
         nx1 = -(g_dev(1, p1a) + tp * (g_dev(1, p1b) - g_dev(1, p1a)))
         ny1 = -(g_dev(2, p1a) + tp * (g_dev(2, p1b) - g_dev(2, p1a)))
         nz1 = -(g_dev(3, p1a) + tp * (g_dev(3, p1b) - g_dev(3, p1a)))
         gnrm = sqrt(nx1 * nx1 + ny1 * ny1 + nz1 * nz1)
         if (gnrm > 1.0e-20_R4P) then ; nx1 = nx1 / gnrm ; ny1 = ny1 / gnrm ; nz1 = nz1 / gnrm ; endif
         sc1 = merge(c_dev(p1a) + tp * (c_dev(p1b) - c_dev(p1a)), 0.0_R4P, has_col_i /= 0_I4P)

         fa = f_dev(p2a) ; fb = f_dev(p2b) ; den = fb - fa
         tp = merge(0.5_R4P, min(1.0_R4P, max(0.0_R4P, (level - fa) / merge(den, 1.0_R4P, abs(den) > 1.0e-20_R4P))), &
                    abs(den) <= 1.0e-20_R4P)
         qx2 = p_dev(1, p2a) + tp * (p_dev(1, p2b) - p_dev(1, p2a))
         qy2 = p_dev(2, p2a) + tp * (p_dev(2, p2b) - p_dev(2, p2a))
         qz2 = p_dev(3, p2a) + tp * (p_dev(3, p2b) - p_dev(3, p2a))
         nx2 = -(g_dev(1, p2a) + tp * (g_dev(1, p2b) - g_dev(1, p2a)))
         ny2 = -(g_dev(2, p2a) + tp * (g_dev(2, p2b) - g_dev(2, p2a)))
         nz2 = -(g_dev(3, p2a) + tp * (g_dev(3, p2b) - g_dev(3, p2a)))
         gnrm = sqrt(nx2 * nx2 + ny2 * ny2 + nz2 * nz2)
         if (gnrm > 1.0e-20_R4P) then ; nx2 = nx2 / gnrm ; ny2 = ny2 / gnrm ; nz2 = nz2 / gnrm ; endif
         sc2 = merge(c_dev(p2a) + tp * (c_dev(p2b) - c_dev(p2a)), 0.0_R4P, has_col_i /= 0_I4P)

         fa = f_dev(p3a) ; fb = f_dev(p3b) ; den = fb - fa
         tp = merge(0.5_R4P, min(1.0_R4P, max(0.0_R4P, (level - fa) / merge(den, 1.0_R4P, abs(den) > 1.0e-20_R4P))), &
                    abs(den) <= 1.0e-20_R4P)
         qx3 = p_dev(1, p3a) + tp * (p_dev(1, p3b) - p_dev(1, p3a))
         qy3 = p_dev(2, p3a) + tp * (p_dev(2, p3b) - p_dev(2, p3a))
         qz3 = p_dev(3, p3a) + tp * (p_dev(3, p3b) - p_dev(3, p3a))
         nx3 = -(g_dev(1, p3a) + tp * (g_dev(1, p3b) - g_dev(1, p3a)))
         ny3 = -(g_dev(2, p3a) + tp * (g_dev(2, p3b) - g_dev(2, p3a)))
         nz3 = -(g_dev(3, p3a) + tp * (g_dev(3, p3b) - g_dev(3, p3a)))
         gnrm = sqrt(nx3 * nx3 + ny3 * ny3 + nz3 * nz3)
         if (gnrm > 1.0e-20_R4P) then ; nx3 = nx3 / gnrm ; ny3 = ny3 / gnrm ; nz3 = nz3 / gnrm ; endif
         sc3 = merge(c_dev(p3a) + tp * (c_dev(p3b) - c_dev(p3a)), 0.0_R4P, has_col_i /= 0_I4P)

         e1x = qx2 - qx1 ; e1y = qy2 - qy1 ; e1z = qz2 - qz1
         e2x = qx3 - qx1 ; e2y = qy3 - qy1 ; e2z = qz3 - qz1
         fnx = e1y * e2z - e1z * e2y ; fny = e1z * e2x - e1x * e2z ; fnz = e1x * e2y - e1y * e2x
         navx = nx1 + nx2 + nx3 ; navy = ny1 + ny2 + ny3 ; navz = nz1 + nz2 + nz3
         if (fnx * navx + fny * navy + fnz * navz < 0.0_R4P) then
            tmp = qx2 ; qx2 = qx3 ; qx3 = tmp ; tmp = qy2 ; qy2 = qy3 ; qy3 = tmp ; tmp = qz2 ; qz2 = qz3 ; qz3 = tmp
            tmp = nx2 ; nx2 = nx3 ; nx3 = tmp ; tmp = ny2 ; ny2 = ny3 ; ny3 = tmp ; tmp = nz2 ; nz2 = nz3 ; nz3 = tmp
            tmp = sc2 ; sc2 = sc3 ; sc3 = tmp
         endif
         v_out_dev(1, 1, tid) = qx1 ; v_out_dev(2, 1, tid) = qy1 ; v_out_dev(3, 1, tid) = qz1
         v_out_dev(1, 2, tid) = qx2 ; v_out_dev(2, 2, tid) = qy2 ; v_out_dev(3, 2, tid) = qz2
         v_out_dev(1, 3, tid) = qx3 ; v_out_dev(2, 3, tid) = qy3 ; v_out_dev(3, 3, tid) = qz3
         n_out_dev(1, 1, tid) = nx1 ; n_out_dev(2, 1, tid) = ny1 ; n_out_dev(3, 1, tid) = nz1
         n_out_dev(1, 2, tid) = nx2 ; n_out_dev(2, 2, tid) = ny2 ; n_out_dev(3, 2, tid) = nz2
         n_out_dev(1, 3, tid) = nx3 ; n_out_dev(2, 3, tid) = ny3 ; n_out_dev(3, 3, tid) = nz3
         if (has_col_i /= 0_I4P) then
            s_out_dev(1, tid) = sc1 ; s_out_dev(2, tid) = sc2 ; s_out_dev(3, tid) = sc3
         endif
      elseif (n_in == 2_I4P) then
         ! Quad split: (i1-o1, i1-o2, i2-o2, i2-o1) -> tris (1,2,3) and (1,3,4)
         p1a = i1 ; p1b = o1 ; p2a = i1 ; p2b = o2 ; p3a = i2 ; p3b = o2 ; p4a = i2 ; p4b = o1

         fa = f_dev(p1a) ; fb = f_dev(p1b) ; den = fb - fa
         tp = merge(0.5_R4P, min(1.0_R4P, max(0.0_R4P, (level - fa) / merge(den, 1.0_R4P, abs(den) > 1.0e-20_R4P))), &
                    abs(den) <= 1.0e-20_R4P)
         qx1 = p_dev(1, p1a) + tp * (p_dev(1, p1b) - p_dev(1, p1a))
         qy1 = p_dev(2, p1a) + tp * (p_dev(2, p1b) - p_dev(2, p1a))
         qz1 = p_dev(3, p1a) + tp * (p_dev(3, p1b) - p_dev(3, p1a))
         nx1 = -(g_dev(1, p1a) + tp * (g_dev(1, p1b) - g_dev(1, p1a)))
         ny1 = -(g_dev(2, p1a) + tp * (g_dev(2, p1b) - g_dev(2, p1a)))
         nz1 = -(g_dev(3, p1a) + tp * (g_dev(3, p1b) - g_dev(3, p1a)))
         gnrm = sqrt(nx1 * nx1 + ny1 * ny1 + nz1 * nz1)
         if (gnrm > 1.0e-20_R4P) then ; nx1 = nx1 / gnrm ; ny1 = ny1 / gnrm ; nz1 = nz1 / gnrm ; endif
         sc1 = merge(c_dev(p1a) + tp * (c_dev(p1b) - c_dev(p1a)), 0.0_R4P, has_col_i /= 0_I4P)

         fa = f_dev(p2a) ; fb = f_dev(p2b) ; den = fb - fa
         tp = merge(0.5_R4P, min(1.0_R4P, max(0.0_R4P, (level - fa) / merge(den, 1.0_R4P, abs(den) > 1.0e-20_R4P))), &
                    abs(den) <= 1.0e-20_R4P)
         qx2 = p_dev(1, p2a) + tp * (p_dev(1, p2b) - p_dev(1, p2a))
         qy2 = p_dev(2, p2a) + tp * (p_dev(2, p2b) - p_dev(2, p2a))
         qz2 = p_dev(3, p2a) + tp * (p_dev(3, p2b) - p_dev(3, p2a))
         nx2 = -(g_dev(1, p2a) + tp * (g_dev(1, p2b) - g_dev(1, p2a)))
         ny2 = -(g_dev(2, p2a) + tp * (g_dev(2, p2b) - g_dev(2, p2a)))
         nz2 = -(g_dev(3, p2a) + tp * (g_dev(3, p2b) - g_dev(3, p2a)))
         gnrm = sqrt(nx2 * nx2 + ny2 * ny2 + nz2 * nz2)
         if (gnrm > 1.0e-20_R4P) then ; nx2 = nx2 / gnrm ; ny2 = ny2 / gnrm ; nz2 = nz2 / gnrm ; endif
         sc2 = merge(c_dev(p2a) + tp * (c_dev(p2b) - c_dev(p2a)), 0.0_R4P, has_col_i /= 0_I4P)

         fa = f_dev(p3a) ; fb = f_dev(p3b) ; den = fb - fa
         tp = merge(0.5_R4P, min(1.0_R4P, max(0.0_R4P, (level - fa) / merge(den, 1.0_R4P, abs(den) > 1.0e-20_R4P))), &
                    abs(den) <= 1.0e-20_R4P)
         qx3 = p_dev(1, p3a) + tp * (p_dev(1, p3b) - p_dev(1, p3a))
         qy3 = p_dev(2, p3a) + tp * (p_dev(2, p3b) - p_dev(2, p3a))
         qz3 = p_dev(3, p3a) + tp * (p_dev(3, p3b) - p_dev(3, p3a))
         nx3 = -(g_dev(1, p3a) + tp * (g_dev(1, p3b) - g_dev(1, p3a)))
         ny3 = -(g_dev(2, p3a) + tp * (g_dev(2, p3b) - g_dev(2, p3a)))
         nz3 = -(g_dev(3, p3a) + tp * (g_dev(3, p3b) - g_dev(3, p3a)))
         gnrm = sqrt(nx3 * nx3 + ny3 * ny3 + nz3 * nz3)
         if (gnrm > 1.0e-20_R4P) then ; nx3 = nx3 / gnrm ; ny3 = ny3 / gnrm ; nz3 = nz3 / gnrm ; endif
         sc3 = merge(c_dev(p3a) + tp * (c_dev(p3b) - c_dev(p3a)), 0.0_R4P, has_col_i /= 0_I4P)

         fa = f_dev(p4a) ; fb = f_dev(p4b) ; den = fb - fa
         tp = merge(0.5_R4P, min(1.0_R4P, max(0.0_R4P, (level - fa) / merge(den, 1.0_R4P, abs(den) > 1.0e-20_R4P))), &
                    abs(den) <= 1.0e-20_R4P)
         qx4 = p_dev(1, p4a) + tp * (p_dev(1, p4b) - p_dev(1, p4a))
         qy4 = p_dev(2, p4a) + tp * (p_dev(2, p4b) - p_dev(2, p4a))
         qz4 = p_dev(3, p4a) + tp * (p_dev(3, p4b) - p_dev(3, p4a))
         nx4 = -(g_dev(1, p4a) + tp * (g_dev(1, p4b) - g_dev(1, p4a)))
         ny4 = -(g_dev(2, p4a) + tp * (g_dev(2, p4b) - g_dev(2, p4a)))
         nz4 = -(g_dev(3, p4a) + tp * (g_dev(3, p4b) - g_dev(3, p4a)))
         gnrm = sqrt(nx4 * nx4 + ny4 * ny4 + nz4 * nz4)
         if (gnrm > 1.0e-20_R4P) then ; nx4 = nx4 / gnrm ; ny4 = ny4 / gnrm ; nz4 = nz4 / gnrm ; endif
         sc4 = merge(c_dev(p4a) + tp * (c_dev(p4b) - c_dev(p4a)), 0.0_R4P, has_col_i /= 0_I4P)

         ! Tri 1: (1, 2, 3)
         e1x = qx2 - qx1 ; e1y = qy2 - qy1 ; e1z = qz2 - qz1
         e2x = qx3 - qx1 ; e2y = qy3 - qy1 ; e2z = qz3 - qz1
         fnx = e1y * e2z - e1z * e2y ; fny = e1z * e2x - e1x * e2z ; fnz = e1x * e2y - e1y * e2x
         navx = nx1 + nx2 + nx3 ; navy = ny1 + ny2 + ny3 ; navz = nz1 + nz2 + nz3
         if (fnx * navx + fny * navy + fnz * navz < 0.0_R4P) then
            v_out_dev(1, 1, tid) = qx1 ; v_out_dev(2, 1, tid) = qy1 ; v_out_dev(3, 1, tid) = qz1
            v_out_dev(1, 2, tid) = qx3 ; v_out_dev(2, 2, tid) = qy3 ; v_out_dev(3, 2, tid) = qz3
            v_out_dev(1, 3, tid) = qx2 ; v_out_dev(2, 3, tid) = qy2 ; v_out_dev(3, 3, tid) = qz2
            n_out_dev(1, 1, tid) = nx1 ; n_out_dev(2, 1, tid) = ny1 ; n_out_dev(3, 1, tid) = nz1
            n_out_dev(1, 2, tid) = nx3 ; n_out_dev(2, 2, tid) = ny3 ; n_out_dev(3, 2, tid) = nz3
            n_out_dev(1, 3, tid) = nx2 ; n_out_dev(2, 3, tid) = ny2 ; n_out_dev(3, 3, tid) = nz2
            if (has_col_i /= 0_I4P) then ; s_out_dev(1, tid) = sc1 ; s_out_dev(2, tid) = sc3 ; s_out_dev(3, tid) = sc2 ; endif
         else
            v_out_dev(1, 1, tid) = qx1 ; v_out_dev(2, 1, tid) = qy1 ; v_out_dev(3, 1, tid) = qz1
            v_out_dev(1, 2, tid) = qx2 ; v_out_dev(2, 2, tid) = qy2 ; v_out_dev(3, 2, tid) = qz2
            v_out_dev(1, 3, tid) = qx3 ; v_out_dev(2, 3, tid) = qy3 ; v_out_dev(3, 3, tid) = qz3
            n_out_dev(1, 1, tid) = nx1 ; n_out_dev(2, 1, tid) = ny1 ; n_out_dev(3, 1, tid) = nz1
            n_out_dev(1, 2, tid) = nx2 ; n_out_dev(2, 2, tid) = ny2 ; n_out_dev(3, 2, tid) = nz2
            n_out_dev(1, 3, tid) = nx3 ; n_out_dev(2, 3, tid) = ny3 ; n_out_dev(3, 3, tid) = nz3
            if (has_col_i /= 0_I4P) then ; s_out_dev(1, tid) = sc1 ; s_out_dev(2, tid) = sc2 ; s_out_dev(3, tid) = sc3 ; endif
         endif

         ! Tri 2: (1, 3, 4)
         e1x = qx3 - qx1 ; e1y = qy3 - qy1 ; e1z = qz3 - qz1
         e2x = qx4 - qx1 ; e2y = qy4 - qy1 ; e2z = qz4 - qz1
         fnx = e1y * e2z - e1z * e2y ; fny = e1z * e2x - e1x * e2z ; fnz = e1x * e2y - e1y * e2x
         navx = nx1 + nx3 + nx4 ; navy = ny1 + ny3 + ny4 ; navz = nz1 + nz3 + nz4
         if (fnx * navx + fny * navy + fnz * navz < 0.0_R4P) then
            v_out_dev(1, 1, tid + 1_I4P) = qx1 ; v_out_dev(2, 1, tid + 1_I4P) = qy1 ; v_out_dev(3, 1, tid + 1_I4P) = qz1
            v_out_dev(1, 2, tid + 1_I4P) = qx4 ; v_out_dev(2, 2, tid + 1_I4P) = qy4 ; v_out_dev(3, 2, tid + 1_I4P) = qz4
            v_out_dev(1, 3, tid + 1_I4P) = qx3 ; v_out_dev(2, 3, tid + 1_I4P) = qy3 ; v_out_dev(3, 3, tid + 1_I4P) = qz3
            n_out_dev(1, 1, tid + 1_I4P) = nx1 ; n_out_dev(2, 1, tid + 1_I4P) = ny1 ; n_out_dev(3, 1, tid + 1_I4P) = nz1
            n_out_dev(1, 2, tid + 1_I4P) = nx4 ; n_out_dev(2, 2, tid + 1_I4P) = ny4 ; n_out_dev(3, 2, tid + 1_I4P) = nz4
            n_out_dev(1, 3, tid + 1_I4P) = nx3 ; n_out_dev(2, 3, tid + 1_I4P) = ny3 ; n_out_dev(3, 3, tid + 1_I4P) = nz3
            if (has_col_i /= 0_I4P) then
               s_out_dev(1, tid + 1_I4P) = sc1 ; s_out_dev(2, tid + 1_I4P) = sc4 ; s_out_dev(3, tid + 1_I4P) = sc3
            endif
         else
            v_out_dev(1, 1, tid + 1_I4P) = qx1 ; v_out_dev(2, 1, tid + 1_I4P) = qy1 ; v_out_dev(3, 1, tid + 1_I4P) = qz1
            v_out_dev(1, 2, tid + 1_I4P) = qx3 ; v_out_dev(2, 2, tid + 1_I4P) = qy3 ; v_out_dev(3, 2, tid + 1_I4P) = qz3
            v_out_dev(1, 3, tid + 1_I4P) = qx4 ; v_out_dev(2, 3, tid + 1_I4P) = qy4 ; v_out_dev(3, 3, tid + 1_I4P) = qz4
            n_out_dev(1, 1, tid + 1_I4P) = nx1 ; n_out_dev(2, 1, tid + 1_I4P) = ny1 ; n_out_dev(3, 1, tid + 1_I4P) = nz1
            n_out_dev(1, 2, tid + 1_I4P) = nx3 ; n_out_dev(2, 2, tid + 1_I4P) = ny3 ; n_out_dev(3, 2, tid + 1_I4P) = nz3
            n_out_dev(1, 3, tid + 1_I4P) = nx4 ; n_out_dev(2, 3, tid + 1_I4P) = ny4 ; n_out_dev(3, 3, tid + 1_I4P) = nz4
            if (has_col_i /= 0_I4P) then
               s_out_dev(1, tid + 1_I4P) = sc1 ; s_out_dev(2, tid + 1_I4P) = sc3 ; s_out_dev(3, tid + 1_I4P) = sc4
            endif
         endif
      endif
   enddo
   endsubroutine mt_emit_tris_dev
endmodule foresight_isosurface_kernels
