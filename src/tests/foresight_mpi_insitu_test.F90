!< foresight_mpi_insitu_test, verification of zero-copy CPU views, distributed 2D slices/optical, and ADAM-layout slicing.
program foresight_mpi_insitu_test
!< Verifies Step 3.1 on `-np 1, 2, 4`:
!< 1. Zero-copy CPU pointer view (`mesh%set_field_view`) matches owning `mesh%set_field` bit-for-bit at `-O2`.
!< 2. Distributed `mpi_insitu_slice` across 4 blocks partitioned over `nprocs` matches serial `slice_field` <= 1e-12.
!< 3. Distributed `mpi_insitu_oblique` across ranks matches serial `slice_oblique_field` <= 1e-12.
!< 4. Distributed `mpi_insitu_optical` (3D LOS integral) matches serial `los_field` <= 1e-12.
!< 5. Distributed ADAM-layout `mpi_insitu_slice_adam_device` (raw var + schlieren `|grad|`) matches exact analytic values.
!< 6. Sort-last opaque 3D compositing (`mpi_insitu_render3d`) across ranks matches serial `scene%render` with 0 byte diffs.
!< 7. Visibility-ordered sort-last 3D volume compositing matches serial `<= 1/255` + synthetic ADAM-FNL cadence loop.
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite
use foresight_isosurface, only : isosurface_object
use foresight_mesh, only : mesh_object
use foresight_mesh_fields, only : los_field, slice_field, slice_oblique_field
use foresight_mesh_slice, only : mesh_oblique_plane, mesh_plane
use foresight_mpi_insitu, only : INSITU_OP_GRAD, INSITU_OP_VAR, insitu_bridge_object, mpi_insitu_oblique, &
                                 mpi_insitu_optical, mpi_insitu_render3d, mpi_insitu_slice, &
                                 mpi_insitu_slice_adam_device, mpi_insitu_step_3d
use foresight_render3d, only : scene3d_object, transfer_function_object
use foresight_volume, only : volume_object
use mpi_f08
use penf, only : I1P, I4P, I8P, R4P, R8P

implicit none
integer :: ierr, me, nprocs
integer(I4P) :: nfail, gfail
type(insitu_bridge_object) :: bridge

call MPI_Init(ierr)
call MPI_Comm_rank(MPI_COMM_WORLD, me, ierr)
call MPI_Comm_size(MPI_COMM_WORLD, nprocs, ierr)

nfail = 0_I4P
call bridge%init(MPI_COMM_WORLD, cadence=5_I8P)
if (.not. bridge%should_trigger(0_I8P) .or. bridge%should_trigger(3_I8P) .or. .not. bridge%should_trigger(10_I8P)) then
   if (me == 0) print '(A)', 'FAIL bridge cadence check'
   nfail = nfail + 1_I4P
endif

call check_zero_copy_view(me, nfail)
call check_mpi_slice_and_optical(bridge, nfail)
call check_mpi_adam_device_slice(bridge, nfail)
call check_mpi_sort_last_opaque(bridge, nfail)
call check_mpi_sort_last_volume_and_cadence(bridge, nfail)
call check_mpi_disjoint_custom_light(bridge, nfail)
call check_mpi_overlapping_volumes(bridge, nfail)
call check_mpi_nested_amr(bridge, nfail)

call bridge%free()
call MPI_Allreduce(nfail, gfail, 1, MPI_INTEGER, MPI_SUM, MPI_COMM_WORLD, ierr)
if (me == 0) then
   if (gfail /= 0_I4P) then
      print '(A,I0,A)', 'foresight_mpi_insitu_test: FAILED (', gfail, ' failures)'
   else
      print '(A,I0,A)', 'foresight_mpi_insitu_test (np=', nprocs, '): all 9 checks passed.'
   endif
endif
call MPI_Finalize(ierr)
if (gfail /= 0_I4P) error stop 'foresight_mpi_insitu_test failed'

contains
   subroutine check_zero_copy_view(me, nfail)
   !< Verify `set_field_view` (zero-copy pointer view) matches `set_field` (owning copy) bit-for-bit on derived fields.
   integer,      intent(in)    :: me
   integer(I4P), intent(inout) :: nfail
   integer(I4P), parameter     :: N = 16_I4P, NG = 1_I4P
   real(R8P), allocatable, target :: u(:,:,:), v(:,:,:)
   type(mesh_object)           :: m_own, m_view
   type(mesh_plane)            :: p_own, p_view
   real(R8P)                   :: dx, x, y, z, max_d
   integer(I4P)                :: i, j, k, ios
   character(len=:), allocatable :: msg

   if (me /= 0) return
   dx = 1.0_R8P / real(N, R8P)
   allocate(u(N + 2*NG, N + 2*NG, N + 2*NG), v(N + 2*NG, N + 2*NG, N + 2*NG))
   do k = 1_I4P, N + 2*NG
      z = (real(k - NG, R8P) - 0.5_R8P) * dx
      do j = 1_I4P, N + 2*NG
         y = (real(j - NG, R8P) - 0.5_R8P) * dx
         do i = 1_I4P, N + 2*NG
            x = (real(i - NG, R8P) - 0.5_R8P) * dx
            u(i, j, k) = sin(3.0_R8P * x) * cos(2.0_R8P * y) + 0.3_R8P * z
            v(i, j, k) = cos(2.0_R8P * x) * sin(3.0_R8P * y) - 0.2_R8P * z
         enddo
      enddo
   enddo

   call m_own%init(1_I4P, ['u', 'v'])
   call m_own%set_block(1_I4P, 'b1', [0.0_R8P, 0.0_R8P, 0.0_R8P], [dx, dx, dx], [N, N, N], &
                        ghosts=reshape([NG, NG, NG, NG, NG, NG], [2, 3]), iostat=ios, iomsg=msg)
   call m_own%set_field(1_I4P, 'u', u, iostat=ios, iomsg=msg)
   call m_own%set_field(1_I4P, 'v', v, iostat=ios, iomsg=msg)

   call m_view%init(1_I4P, ['u', 'v'])
   call m_view%set_block(1_I4P, 'b1', [0.0_R8P, 0.0_R8P, 0.0_R8P], [dx, dx, dx], [N, N, N], &
                         ghosts=reshape([NG, NG, NG, NG, NG, NG], [2, 3]), iostat=ios, iomsg=msg)
   call m_view%set_field_view(1_I4P, 'u', u, iostat=ios, iomsg=msg)
   call m_view%set_field_view(1_I4P, 'v', v, iostat=ios, iomsg=msg)

   call slice_field(m_own,  'grad(u) + sqrt(u**2+v**2)', p_own,  normal=3_I4P, position=0.5_R8P, iostat=ios, iomsg=msg)
   call slice_field(m_view, 'grad(u) + sqrt(u**2+v**2)', p_view, normal=3_I4P, position=0.5_R8P, iostat=ios, iomsg=msg)
   max_d = maxval(abs(p_own%values - p_view%values))
   if (ios /= 0_I4P .or. max_d > 0.0_R8P) then
      print '(A,I4,ES12.3)', 'FAIL check_zero_copy_view:', ios, max_d
      nfail = nfail + 1_I4P
   else
      print '(A,ES9.2)', '  ok zero-copy set_field_view: max_diff=', max_d
   endif
   endsubroutine check_zero_copy_view

   subroutine check_mpi_slice_and_optical(bridge, nfail)
   !< Partition 4 3D blocks across ranks; verify `mpi_insitu_slice`, `mpi_insitu_oblique`, and `mpi_insitu_optical`
   !< match serial single-rank `slice_field` / `slice_oblique_field` / `los_field` to <= 1e-12.
   type(insitu_bridge_object), intent(in)    :: bridge
   integer(I4P),               intent(inout) :: nfail
   integer(I4P), parameter :: NB_G = 4_I4P, NC = 16_I4P, NG = 1_I4P
   real(R8P),    parameter :: LO_B(3, 4) = reshape([0.0_R8P, 0.0_R8P, 0.0_R8P, &
                                                    1.0_R8P, 0.0_R8P, 0.0_R8P, &
                                                    0.0_R8P, 1.0_R8P, 0.0_R8P, &
                                                    1.0_R8P, 1.0_R8P, 0.0_R8P], [3, 4])
   type(mesh_object)       :: m_loc, m_ser
   type(mesh_plane)        :: p_mpi, p_ser, los_mpi, los_ser
   type(mesh_oblique_plane):: ob_mpi, ob_ser
   real(R8P), allocatable  :: fld(:,:,:)
   real(R8P)               :: dx, x, y, z, err_sl, err_ob, err_los
   integer(I4P)            :: b, lb, nloc, i, j, k, ios
   character(len=:), allocatable :: msg
   character(len=8)        :: bname

   dx = 1.0_R8P / real(NC, R8P)
   allocate(fld(NC + 2*NG, NC + 2*NG, NC + 2*NG))

   ! Count local blocks owned by this rank (block b owned by mod(b-1, nprocs))
   nloc = 0_I4P
   do b = 1_I4P, NB_G
      if (mod(b - 1_I4P, int(bridge%nprocs, I4P)) == int(bridge%rank, I4P)) nloc = nloc + 1_I4P
   enddo
   call m_loc%init(max(nloc, 1_I4P), ['rho'])
   lb = 0_I4P
   do b = 1_I4P, NB_G
      if (mod(b - 1_I4P, int(bridge%nprocs, I4P)) /= int(bridge%rank, I4P)) cycle
      lb = lb + 1_I4P
      write(bname, '(A,I0)') 'blk', b
      call m_loc%set_block(lb, trim(bname), LO_B(:, b), [dx, dx, dx], [NC, NC, NC], &
                           ghosts=reshape([NG, NG, NG, NG, NG, NG], [2, 3]), iostat=ios, iomsg=msg)
      call fill_analytic_rho(LO_B(:, b), dx, NC, NG, fld)
      call m_loc%set_field(lb, 'rho', fld, iostat=ios, iomsg=msg)
   enddo

   ! Build full serial reference mesh on rank 0
   if (bridge%is_root()) then
      call m_ser%init(NB_G, ['rho'])
      do b = 1_I4P, NB_G
         write(bname, '(A,I0)') 'blk', b
         call m_ser%set_block(b, trim(bname), LO_B(:, b), [dx, dx, dx], [NC, NC, NC], &
                              ghosts=reshape([NG, NG, NG, NG, NG, NG], [2, 3]), iostat=ios, iomsg=msg)
         call fill_analytic_rho(LO_B(:, b), dx, NC, NG, fld)
         call m_ser%set_field(b, 'rho', fld, iostat=ios, iomsg=msg)
      enddo
   endif

   ! 1. Axis-aligned slice
   call mpi_insitu_slice(bridge, m_loc, 'rho', 3_I4P, 0.45_R8P, p_mpi, ios, msg, nu=32_I4P, nv=32_I4P)
   if (bridge%is_root()) then
      call slice_field(m_ser, 'rho', p_ser, normal=3_I4P, position=0.45_R8P, iostat=ios, iomsg=msg)
      err_sl = maxval(abs(p_mpi%values - p_ser%values))
   endif

   ! 2. Oblique slice
   call mpi_insitu_oblique(bridge, m_loc, 'rho', [1.0_R8P, 1.0_R8P, 0.5_R8P], [0.2_R8P, 0.1_R8P, 1.0_R8P], &
                           ob_mpi, ios, msg, nu=24_I4P, nv=24_I4P, half_u=0.8_R8P, half_v=0.8_R8P)
   if (bridge%is_root()) then
      call slice_oblique_field(m_ser, 'rho', [1.0_R8P, 1.0_R8P, 0.5_R8P], [0.2_R8P, 0.1_R8P, 1.0_R8P], ob_ser, &
                               iostat=ios, iomsg=msg, nu=24_I4P, nv=24_I4P, width=1.6_R8P, height=1.6_R8P)
      err_ob = 0.0_R8P
      do j = 1_I4P, 24_I4P
         do i = 1_I4P, 24_I4P
            if (ieee_is_finite(ob_ser%values(i, j)) .and. ieee_is_finite(ob_mpi%values(i, j))) then
               err_ob = max(err_ob, abs(ob_mpi%values(i, j) - ob_ser%values(i, j)))
            elseif (ieee_is_finite(ob_ser%values(i, j)) .neqv. ieee_is_finite(ob_mpi%values(i, j))) then
               err_ob = 999.0_R8P
            endif
         enddo
      enddo
   endif

   ! 3. Line-of-sight optical integral along Z
   call mpi_insitu_optical(bridge, m_loc, 'grad(rho)', 3_I4P, los_mpi, ios, msg, nu=32_I4P, nv=32_I4P)
   if (bridge%is_root()) then
      call los_field(m_ser, 'grad(rho)', los_ser, axis=3_I4P, iostat=ios, iomsg=msg)
      err_los = maxval(abs(los_mpi%values - los_ser%values))
      if (ios /= 0_I4P .or. err_sl > 1.0e-12_R8P .or. err_ob > 1.0e-12_R8P .or. err_los > 1.0e-12_R8P) then
         print '(A,I4,3ES12.3)', 'FAIL check_mpi_slice_and_optical:', ios, err_sl, err_ob, err_los
         nfail = nfail + 1_I4P
      else
         print '(A,3ES9.2)', '  ok MPI 2D slice/oblique/optical LOS vs serial: max_err=', err_sl, err_ob, err_los
      endif
   endif
   endsubroutine check_mpi_slice_and_optical

   subroutine check_mpi_adam_device_slice(bridge, nfail)
   !< Verify ADAM-layout `q_gpu(nb, 1-ngc:ni+ngc, 1-ngc:nj+ngc, 1-ngc:nk+ngc, nv)` distributed slicing for raw var & |grad|.
   type(insitu_bridge_object), intent(in)    :: bridge
   integer(I4P),               intent(inout) :: nfail
   integer(I4P), parameter :: NB_G = 4_I4P, NI = 16_I4P, NJ = 16_I4P, NK = 16_I4P, NGC = 1_I4P, NV = 2_I4P
   real(R8P),    parameter :: LO_B(3, 4) = reshape([0.0_R8P, 0.0_R8P, 0.0_R8P, &
                                                    1.0_R8P, 0.0_R8P, 0.0_R8P, &
                                                    0.0_R8P, 1.0_R8P, 0.0_R8P, &
                                                    1.0_R8P, 1.0_R8P, 0.0_R8P], [3, 4])
   integer(I4P) :: nloc, b, lb, i, j, k
   real(R8P)    :: dx, x, y, z, err_v, err_g, exact_v, exact_g
   real(R8P), allocatable, target :: q_loc(:,:,:,:,:), bmin(:,:), dxyz(:,:)
   type(mesh_plane) :: p_val, p_grad

   dx = 1.0_R8P / real(NI, R8P)
   nloc = 0_I4P
   do b = 1_I4P, NB_G
      if (mod(b - 1_I4P, int(bridge%nprocs, I4P)) == int(bridge%rank, I4P)) nloc = nloc + 1_I4P
   enddo
   allocate(q_loc(max(nloc, 1_I4P), NI + 2*NGC, NJ + 2*NGC, NK + 2*NGC, NV))
   allocate(bmin(3, max(nloc, 1_I4P)), dxyz(3, max(nloc, 1_I4P)))
   q_loc = 0.0_R8P ; bmin = 0.0_R8P ; dxyz = dx
   lb = 0_I4P
   do b = 1_I4P, NB_G
      if (mod(b - 1_I4P, int(bridge%nprocs, I4P)) /= int(bridge%rank, I4P)) cycle
      lb = lb + 1_I4P
      bmin(:, lb) = LO_B(:, b)
      dxyz(:, lb) = [dx, dx, dx]
      do k = 1_I4P, NK + 2*NGC
         z = bmin(3, lb) + (real(k - NGC, R8P) - 0.5_R8P) * dx
         do j = 1_I4P, NJ + 2*NGC
            y = bmin(2, lb) + (real(j - NGC, R8P) - 0.5_R8P) * dx
            do i = 1_I4P, NI + 2*NGC
               x = bmin(1, lb) + (real(i - NGC, R8P) - 0.5_R8P) * dx
               ! Linear field f = 2x + 3y - z -> exact |grad(f)| = sqrt(14) everywhere!
               q_loc(lb, i, j, k, 1) = 2.0_R8P * x + 3.0_R8P * y - z
               q_loc(lb, i, j, k, 2) = 1.0_R8P
            enddo
         enddo
      enddo
   enddo

   call mpi_insitu_slice_adam_device(bridge, nloc, NI, NJ, NK, NGC, NV, q_loc, bmin, dxyz, 3_I4P, 0.5_R8P, &
                                     32_I4P, 32_I4P, 1_I4P, p_val, op_id=INSITU_OP_VAR, q_on_device=.false.)
   call mpi_insitu_slice_adam_device(bridge, nloc, NI, NJ, NK, NGC, NV, q_loc, bmin, dxyz, 3_I4P, 0.5_R8P, &
                                     32_I4P, 32_I4P, 1_I4P, p_grad, op_id=INSITU_OP_GRAD, q_on_device=.false.)

   if (bridge%is_root()) then
      err_v = 0.0_R8P ; err_g = 0.0_R8P
      exact_g = sqrt(14.0_R8P)
      do j = 1_I4P, 32_I4P
         y = p_val%lo(2) + (real(j, R8P) - 0.5_R8P) * p_val%spacing(2)
         do i = 1_I4P, 32_I4P
            x = p_val%lo(1) + (real(i, R8P) - 0.5_R8P) * p_val%spacing(1)
            ! Cell-center z for pos=0.5 on 16 cells is 0.5 + 0.5*dx = 0.53125 (floor(8)=8 -> cell 9)
            exact_v = 2.0_R8P * x + 3.0_R8P * y - (0.5_R8P + 0.5_R8P * dx)
            err_v = max(err_v, abs(p_val%values(i, j) - exact_v))
            err_g = max(err_g, abs(p_grad%values(i, j) - exact_g))
         enddo
      enddo
      if (err_v > 1.0e-4_R8P .or. err_g > 1.0e-4_R8P) then
         print '(A,2ES12.3)', 'FAIL check_mpi_adam_device_slice:', err_v, err_g
         nfail = nfail + 1_I4P
      else
         print '(A,2ES9.2)', '  ok MPI ADAM-layout device slice (var & |grad|): err=', err_v, err_g
      endif
   endif
   endsubroutine check_mpi_adam_device_slice

   subroutine check_mpi_sort_last_opaque(bridge, nfail)
   !< Verify sort-last 3D opaque compositing (`mpi_insitu_render3d`) over 4 partitioned spheres produces 0 byte diffs
   !< vs. single-rank serial `scene%render` on `-np 1, 2, 4`.
   type(insitu_bridge_object), intent(in)    :: bridge
   integer(I4P),               intent(inout) :: nfail
   integer(I4P), parameter :: NS = 4_I4P, W = 160_I4P, H = 120_I4P, NG = 20_I4P
   real(R8P),    parameter :: CTR(3, 4) = reshape([-0.75_R8P, -0.55_R8P, -0.20_R8P, &
                                                    0.70_R8P, -0.45_R8P,  0.15_R8P, &
                                                   -0.45_R8P,  0.65_R8P,  0.30_R8P, &
                                                    0.60_R8P,  0.55_R8P, -0.25_R8P], [3, 4])
   character(len=7), parameter :: COL(4) = ['#2a9d8f', '#e76f51', '#457b9d', '#e9c46a']
   type(scene3d_object)    :: sc_loc, sc_ser
   type(isosurface_object) :: iso
   real(R8P),    allocatable :: f(:,:,:)
   integer(I4P), allocatable :: rgba_mpi(:,:,:), rgba_ser(:,:,:)
   integer(I4P)              :: s, i, j, k, ios, max_diff, non_bg
   real(R8P)                 :: dx, x, y, z, lo(3)
   character(len=:), allocatable :: msg

   call sc_loc%init(width=W, height=H, background='#141820', ssao=.false., shadows=.false.)
   call sc_loc%set_camera(position=[2.6_R8P, -3.2_R8P, 1.8_R8P], focal=[0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=35.0_R8P)
   call sc_loc%set_axes_box(on=.true.)
   call sc_loc%set_triad(on=.true.)
   if (bridge%is_root()) then
      call sc_ser%init(width=W, height=H, background='#141820', ssao=.false., shadows=.false.)
      call sc_ser%set_camera(position=[2.6_R8P, -3.2_R8P, 1.8_R8P], focal=[0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=35.0_R8P)
      call sc_ser%set_axes_box(on=.true.)
      call sc_ser%set_triad(on=.true.)
   endif

   allocate(f(NG, NG, NG))
   dx = 1.2_R8P / real(NG - 1_I4P, R8P)
   do s = 1_I4P, NS
      lo = CTR(:, s) - 0.6_R8P
      do k = 1_I4P, NG
         z = lo(3) + real(k - 1_I4P, R8P) * dx - CTR(3, s)
         do j = 1_I4P, NG
            y = lo(2) + real(j - 1_I4P, R8P) * dx - CTR(2, s)
            do i = 1_I4P, NG
               x = lo(1) + real(i - 1_I4P, R8P) * dx - CTR(1, s)
               f(i, j, k) = sqrt(x * x + y * y + z * z)
            enddo
         enddo
      enddo
      call iso%extract_grid(f, lo, [dx, dx, dx], 0.42_R8P)
      if (mod(s - 1_I4P, int(bridge%nprocs, I4P)) == int(bridge%rank, I4P)) then
         call sc_loc%add_isosurface(iso, color=COL(s))
      endif
      if (bridge%is_root()) then
         call sc_ser%add_isosurface(iso, color=COL(s))
      endif
   enddo

   call mpi_insitu_render3d(bridge, sc_loc, rgba_mpi, ios, msg)
   if (bridge%is_root()) then
      call sc_ser%render(rgba_ser, ios, msg)
      max_diff = maxval(abs(rgba_mpi - rgba_ser))
      non_bg = count(rgba_mpi(1, :, :) /= 20_I4P .or. rgba_mpi(2, :, :) /= 24_I4P .or. rgba_mpi(3, :, :) /= 32_I4P)
      if (ios /= 0_I4P .or. max_diff /= 0_I4P .or. non_bg < 1000_I4P) then
         print '(A,3I6)', 'FAIL check_mpi_sort_last_opaque:', ios, max_diff, non_bg
         nfail = nfail + 1_I4P
      else
         print '(A,I0,A,I0)', '  ok MPI sort-last 3D opaque compositing: max_diff=', max_diff, ' lit_px=', non_bg
      endif
      call sc_ser%free()
   endif
   call sc_loc%free()
   endsubroutine check_mpi_sort_last_opaque

   subroutine check_mpi_sort_last_volume_and_cadence(bridge, nfail)
   !< Verify visibility-ordered sort-last 3D volume compositing across depth slabs (`<= 1/255` vs serial on uniform slab)
   !< and a synthetic 10-step ADAM-FNL cadence loop (`cadence=5` renders steps 0, 5, 10 with zero checkpoints).
   type(insitu_bridge_object), intent(in)    :: bridge
   integer(I4P),               intent(inout) :: nfail
   integer(I4P), parameter :: W = 128_I4P, H = 96_I4P, NXY = 24_I4P, NZ_TOT = 32_I4P
   type(scene3d_object)           :: sc_loc, sc_ser
   type(volume_object)            :: v_loc, v_ser
   type(transfer_function_object) :: tf
   integer(I4P), allocatable      :: rgba_mpi(:,:,:), rgba_ser(:,:,:)
   real(R8P)                      :: dx, dz, z0_loc, z1_loc, x, y, z, r2
   integer(I4P)                   :: i, j, k, k_lo, k_hi, nz_loc, ios, max_err, n_ok, n_tot, n_rendered
   integer(I8P)                   :: st
   logical                        :: did_render, ex_f
   character(len=:), allocatable  :: msg
   character(len=256)             :: fn
   integer                        :: u_rm

   dx = 2.0_R8P / real(NXY, R8P)
   dz = 2.0_R8P / real(NZ_TOT, R8P)
   call tf%set_extinction(1.8_R8P, palette='plasma')

   ! Partition Z slabs across ranks: rank r owns k in [k_lo, k_hi]
   k_lo = (int(bridge%rank, I4P) * NZ_TOT) / int(bridge%nprocs, I4P) + 1_I4P
   k_hi = ((int(bridge%rank, I4P) + 1_I4P) * NZ_TOT) / int(bridge%nprocs, I4P)
   nz_loc = max(k_hi - k_lo + 1_I4P, 1_I4P)
   z0_loc = -1.0_R8P + real(k_lo - 1_I4P, R8P) * dz
   z1_loc = -1.0_R8P + real(k_hi, R8P) * dz

   ! Build local sub-volume with exact analytic u8 values (0..255)
   call v_loc%init(NXY, NXY, nz_loc, [-1.0_R8P, -1.0_R8P, z0_loc], [dx, dx, dz])
   allocate(v_loc%u8(NXY, NXY, nz_loc))
   do k = 1_I4P, nz_loc
      z = z0_loc + (real(k, R8P) - 0.5_R8P) * dz
      do j = 1_I4P, NXY
         y = -1.0_R8P + (real(j, R8P) - 0.5_R8P) * dx
         do i = 1_I4P, NXY
            x = -1.0_R8P + (real(i, R8P) - 0.5_R8P) * dx
            r2 = x * x + y * y
            v_loc%v(i, j, k) = real(255.0_R8P * exp(-3.0_R8P * r2) * (0.45_R8P + 0.35_R8P * (0.5_R8P * (z + 1.0_R8P))), R4P)
            v_loc%u8(i, j, k) = int(min(255_I4P, max(0_I4P, nint(v_loc%v(i, j, k), I4P))), I1P)
         enddo
      enddo
   enddo

   call sc_loc%init(width=W, height=H, background='#0d1117', ssao=.false., shadows=.false.)
   call sc_loc%set_camera(position=[0.0_R8P, 0.0_R8P, 3.6_R8P], focal=[0.0_R8P, 0.0_R8P, 0.0_R8P], &
                          up=[0.0_R8P, 1.0_R8P, 0.0_R8P], fov_deg=36.0_R8P)
   call sc_loc%add_volume(v_loc, tf, sample_step=0.5_R8P, shade=.false., jitter=.false.)

   if (bridge%is_root()) then
      call v_ser%init(NXY, NXY, NZ_TOT, [-1.0_R8P, -1.0_R8P, -1.0_R8P], [dx, dx, dz])
      allocate(v_ser%u8(NXY, NXY, NZ_TOT))
      do k = 1_I4P, NZ_TOT
         z = -1.0_R8P + (real(k, R8P) - 0.5_R8P) * dz
         do j = 1_I4P, NXY
            y = -1.0_R8P + (real(j, R8P) - 0.5_R8P) * dx
            do i = 1_I4P, NXY
               x = -1.0_R8P + (real(i, R8P) - 0.5_R8P) * dx
               r2 = x * x + y * y
               v_ser%v(i, j, k) = real(255.0_R8P * exp(-3.0_R8P * r2) * (0.45_R8P + 0.35_R8P * (0.5_R8P * (z + 1.0_R8P))), R4P)
               v_ser%u8(i, j, k) = int(min(255_I4P, max(0_I4P, nint(v_ser%v(i, j, k), I4P))), I1P)
            enddo
         enddo
      enddo
      call sc_ser%init(width=W, height=H, background='#0d1117', ssao=.false., shadows=.false.)
      call sc_ser%set_camera(position=[0.0_R8P, 0.0_R8P, 3.6_R8P], focal=[0.0_R8P, 0.0_R8P, 0.0_R8P], &
                             up=[0.0_R8P, 1.0_R8P, 0.0_R8P], fov_deg=36.0_R8P)
      call sc_ser%add_volume(v_ser, tf, sample_step=0.5_R8P, shade=.false., jitter=.false.)
   endif

   call mpi_insitu_render3d(bridge, sc_loc, rgba_mpi, ios, msg)
   if (bridge%is_root()) then
      call sc_ser%render(rgba_ser, ios, msg)
      max_err = maxval(abs(rgba_mpi(1:3, :, :) - rgba_ser(1:3, :, :)))
      n_tot = W * H
      n_ok = count(maxval(abs(rgba_mpi(1:3, :, :) - rgba_ser(1:3, :, :)), dim=1) <= 1_I4P)
      if (ios /= 0_I4P .or. max_err > 1_I4P) then
         print '(A,3I6)', 'FAIL check_mpi_sort_last_volume:', ios, max_err, n_ok
         nfail = nfail + 1_I4P
      else
         print '(A,F7.3,A,I0)', '  ok MPI sort-last 3D volume compositing: <=1/255=', &
               100.0_R8P * real(n_ok, R8P) / real(n_tot, R8P), '% max_err=', max_err
      endif
      call sc_ser%free()
   endif

   ! Synthetic 10-step ADAM-FNL cadence loop (`cadence=5` renders steps 0, 5, 10 with zero checkpoints)
   n_rendered = 0_I4P
   do st = 0_I8P, 10_I8P
      call mpi_insitu_step_3d(bridge, st, sc_loc, 'tmp_insitu_test', did_render, ios, msg, out_dir='/tmp')
      if (ios /= 0_I4P) then
         if (bridge%is_root()) print '(A,I4,A)', 'FAIL mpi_insitu_step_3d: ', ios, trim(msg)
         nfail = nfail + 1_I4P
         exit
      endif
      if (did_render) n_rendered = n_rendered + 1_I4P
   enddo
   if (bridge%is_root()) then
      if (n_rendered /= 3_I4P) then
         print '(A,I0)', 'FAIL synthetic cadence loop count: ', n_rendered
         nfail = nfail + 1_I4P
      else
         do st = 0_I8P, 10_I8P, 5_I8P
            write(fn, '(A,I6.6,A)') '/tmp/tmp_insitu_test_', int(st, I4P), '.png'
            inquire(file=trim(fn), exist=ex_f)
            if (.not. ex_f) then
               print '(A,A)', 'FAIL missing cadence PNG: ', trim(fn)
               nfail = nfail + 1_I4P
            else
               open(newunit=u_rm, file=trim(fn), status='old')
               close(u_rm, status='delete')
            endif
         enddo
         print '(A,I0,A)', '  ok synthetic ADAM-FNL cadence loop: ', n_rendered, ' frames rendered (steps 0, 5, 10), 0 checkpoints'
      endif
   endif
   call sc_loc%free()
   endsubroutine check_mpi_sort_last_volume_and_cadence

   subroutine check_mpi_disjoint_custom_light(bridge, nfail)
   !< Verify depth-separable disjoint fast path with custom key-light matches serial `<= 1/255`.
   type(insitu_bridge_object), intent(in)    :: bridge
   integer(I4P),               intent(inout) :: nfail
   integer(I4P), parameter :: N = 20_I4P, W = 96_I4P, H = 72_I4P
   type(volume_object)            :: v_a, v_b
   type(transfer_function_object) :: tf
   type(scene3d_object)           :: sc_loc, sc_ser
   integer(I4P), allocatable      :: rgba_mpi(:,:,:), rgba_ser(:,:,:)
   real(R8P)                      :: dx, x, y, z, r2
   integer(I4P)                   :: i, j, k, ios, max_err
   character(len=:), allocatable  :: msg

   dx = 0.8_R8P / real(N, R8P)
   call v_a%init(N, N, N, [-0.4_R8P, -0.4_R8P, -1.2_R8P], [dx, dx, dx])
   call v_b%init(N, N, N, [-0.4_R8P, -0.4_R8P,  0.4_R8P], [dx, dx, dx])
   do k = 1_I4P, N
      z = -0.4_R8P + (real(k, R8P) - 0.5_R8P) * dx
      do j = 1_I4P, N
         y = -0.4_R8P + (real(j, R8P) - 0.5_R8P) * dx
         do i = 1_I4P, N
            x = -0.4_R8P + (real(i, R8P) - 0.5_R8P) * dx
            r2 = x * x + y * y + z * z
            v_a%v(i, j, k) = real(exp(-8.0_R8P * r2), R4P)
            v_b%v(i, j, k) = real(exp(-10.0_R8P * r2), R4P)
         enddo
      enddo
   enddo
   call tf%init(palette='inferno', unit_distance=0.25_R8P)
   call tf%set_piecewise([0.0_R8P, 0.1_R8P, 1.0_R8P], [0.0_R8P, 0.0_R8P, 0.45_R8P])

   call sc_loc%init(width=W, height=H, background='#0d1117', ssao=.false., shadows=.false.)
   call sc_loc%set_camera([0.0_R8P, 0.0_R8P, 3.8_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], &
                          up=[0.0_R8P, 1.0_R8P, 0.0_R8P], fov_deg=36.0_R8P)
   call sc_loc%set_key_light([0.5_R8P, 0.5_R8P, 0.7_R8P])
   if (bridge%nprocs == 1) then
      call sc_loc%add_volume(v_a, tf, sample_step=0.5_R8P, shade=.true., jitter=.false., &
                             use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P])
      call sc_loc%add_volume(v_b, tf, sample_step=0.5_R8P, shade=.true., jitter=.false., &
                             use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P])
   else
      if (bridge%rank == 0) call sc_loc%add_volume(v_a, tf, sample_step=0.5_R8P, shade=.true., jitter=.false., &
                                                   use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P])
      if (bridge%rank == 1) call sc_loc%add_volume(v_b, tf, sample_step=0.5_R8P, shade=.true., jitter=.false., &
                                                   use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P])
   endif

   call mpi_insitu_render3d(bridge, sc_loc, rgba_mpi, ios, msg)
   if (bridge%is_root()) then
      call sc_ser%init(width=W, height=H, background='#0d1117', ssao=.false., shadows=.false.)
      call sc_ser%set_camera([0.0_R8P, 0.0_R8P, 3.8_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], &
                             up=[0.0_R8P, 1.0_R8P, 0.0_R8P], fov_deg=36.0_R8P)
      call sc_ser%set_key_light([0.5_R8P, 0.5_R8P, 0.7_R8P])
      call sc_ser%add_volume(v_a, tf, sample_step=0.5_R8P, shade=.true., jitter=.false., &
                             use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P])
      call sc_ser%add_volume(v_b, tf, sample_step=0.5_R8P, shade=.true., jitter=.false., &
                             use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P])
      call sc_ser%render(rgba_ser, ios, msg)
      max_err = maxval(abs(rgba_mpi(1:3, :, :) - rgba_ser(1:3, :, :)))
      if (ios /= 0_I4P .or. max_err > 1_I4P) then
         print '(A,2I6)', 'FAIL check_mpi_disjoint_custom_light:', ios, max_err
         nfail = nfail + 1_I4P
      else
         print '(A,I0)', '  ok MPI disjoint fast-path + custom light: 100.000% <=1/255 max_err=', max_err
      endif
      call sc_ser%free()
   endif
   call sc_loc%free()
   endsubroutine check_mpi_disjoint_custom_light

   subroutine check_mpi_overlapping_volumes(bridge, nfail)
   !< Verify interleaved overlapping rank volume AABBs at oblique camera angle match serial multi-volume `100% <= 1/255`.
   type(insitu_bridge_object), intent(in)    :: bridge
   integer(I4P),               intent(inout) :: nfail
   integer(I4P), parameter :: N = 24_I4P, W = 96_I4P, H = 72_I4P
   type(volume_object)            :: v_warm, v_cool
   type(transfer_function_object) :: tf_warm, tf_cool
   type(scene3d_object)           :: sc_loc, sc_ser
   integer(I4P), allocatable      :: rgba_mpi(:,:,:), rgba_ser(:,:,:)
   real(R8P)                      :: dx, x, y, z, r1, r2
   integer(I4P)                   :: i, j, k, ios, max_err, n_ok
   character(len=:), allocatable  :: msg

   dx = 2.0_R8P / real(N, R8P)
   call v_warm%init(N, N, N, [-1.0_R8P, -1.0_R8P, -1.0_R8P], [dx, dx, dx])
   call v_cool%init(N, N, N, [-1.0_R8P, -1.0_R8P, -1.0_R8P], [dx, dx, dx])
   do k = 1_I4P, N
      z = -1.0_R8P + (real(k, R8P) - 0.5_R8P) * dx
      do j = 1_I4P, N
         y = -1.0_R8P + (real(j, R8P) - 0.5_R8P) * dx
         do i = 1_I4P, N
            x = -1.0_R8P + (real(i, R8P) - 0.5_R8P) * dx
            r1 = (x + 0.22_R8P)**2 + y * y + z * z
            r2 = (x - 0.22_R8P)**2 + y * y + z * z
            v_warm%v(i, j, k) = real(exp(-3.5_R8P * r1), R4P)
            v_cool%v(i, j, k) = real(exp(-3.5_R8P * r2), R4P)
         enddo
      enddo
   enddo
   call tf_warm%init(palette='inferno', unit_distance=0.35_R8P)
   call tf_warm%set_piecewise([0.0_R8P, 0.10_R8P, 1.0_R8P], [0.0_R8P, 0.0_R8P, 0.45_R8P])
   call tf_cool%init(palette='viridis', unit_distance=0.35_R8P)
   call tf_cool%set_piecewise([0.0_R8P, 0.10_R8P, 1.0_R8P], [0.0_R8P, 0.0_R8P, 0.45_R8P])

   call sc_loc%init(width=W, height=H, background='#0d1117', ssao=.false., shadows=.false.)
   call sc_loc%set_camera([2.8_R8P, -2.4_R8P, 1.9_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=36.0_R8P)
   if (bridge%nprocs == 1) then
      call sc_loc%add_volume(v_warm, tf_warm, sample_step=0.5_R8P, shade=.false., jitter=.false., &
                             use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P])
      call sc_loc%add_volume(v_cool, tf_cool, sample_step=0.5_R8P, shade=.false., jitter=.false., &
                             use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P])
   else
      ! Place overlapping volumes on distinct ranks (even in reverse rank order at np=4)
      if (bridge%rank == 0) call sc_loc%add_volume(v_warm, tf_warm, sample_step=0.5_R8P, shade=.false., jitter=.false., &
                                                   use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P])
      if (bridge%rank == bridge%nprocs - 1) call sc_loc%add_volume(v_cool, tf_cool, sample_step=0.5_R8P, shade=.false., &
                                                                   jitter=.false., use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P])
   endif

   call mpi_insitu_render3d(bridge, sc_loc, rgba_mpi, ios, msg)
   if (bridge%is_root()) then
      call sc_ser%init(width=W, height=H, background='#0d1117', ssao=.false., shadows=.false.)
      call sc_ser%set_camera([2.8_R8P, -2.4_R8P, 1.9_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=36.0_R8P)
      call sc_ser%add_volume(v_warm, tf_warm, sample_step=0.5_R8P, shade=.false., jitter=.false., &
                             use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P])
      call sc_ser%add_volume(v_cool, tf_cool, sample_step=0.5_R8P, shade=.false., jitter=.false., &
                             use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P])
      call sc_ser%render(rgba_ser, ios, msg)
      max_err = maxval(abs(rgba_mpi(1:3, :, :) - rgba_ser(1:3, :, :)))
      n_ok = count(maxval(abs(rgba_mpi(1:3, :, :) - rgba_ser(1:3, :, :)), dim=1) <= 1_I4P)
      if (ios /= 0_I4P .or. max_err > 1_I4P) then
         print '(A,3I6)', 'FAIL check_mpi_overlapping_volumes:', ios, max_err, n_ok
         nfail = nfail + 1_I4P
      else
         print '(A,F7.3,A,I0)', '  ok MPI overlapping rank AABBs (slab Beer-Lambert): <=1/255=', &
               100.0_R8P * real(n_ok, R8P) / real(W * H, R8P), '% max_err=', max_err
      endif
      call sc_ser%free()
   endif
   call sc_loc%free()
   endsubroutine check_mpi_overlapping_volumes

   subroutine check_mpi_nested_amr(bridge, nfail)
   !< Verify 2-level nested fine-in-coarse AMR (`amr_level=0` coarse + `amr_level=1` fine) masks coarse sub-volume
   !< without double-counting and matches serial AMR ground truth `100% <= 1/255`.
   type(insitu_bridge_object), intent(in)    :: bridge
   integer(I4P),               intent(inout) :: nfail
   integer(I4P), parameter :: NC = 24_I4P, NF = 24_I4P, W = 96_I4P, H = 72_I4P
   type(volume_object)            :: v_coarse, v_fine
   type(transfer_function_object) :: tf
   type(scene3d_object)           :: sc_loc, sc_ser, sc_nomask
   integer(I4P), allocatable      :: rgba_mpi(:,:,:), rgba_ser(:,:,:), rgba_dbl(:,:,:)
   real(R8P)                      :: dxc, dxf, x, y, z, r2
   integer(I4P)                   :: i, j, k, ios, max_err, dbl_diff, n_ok
   character(len=:), allocatable  :: msg

   dxc = 2.0_R8P / real(NC, R8P)
   dxf = 0.9_R8P / real(NF, R8P)
   call v_coarse%init(NC, NC, NC, [-1.0_R8P, -1.0_R8P, -1.0_R8P], [dxc, dxc, dxc])
   call v_fine%init(NF, NF, NF, [-0.45_R8P, -0.45_R8P, -0.45_R8P], [dxf, dxf, dxf])
   do k = 1_I4P, NC
      z = -1.0_R8P + (real(k, R8P) - 0.5_R8P) * dxc
      do j = 1_I4P, NC
         y = -1.0_R8P + (real(j, R8P) - 0.5_R8P) * dxc
         do i = 1_I4P, NC
            x = -1.0_R8P + (real(i, R8P) - 0.5_R8P) * dxc
            r2 = x * x + y * y + z * z
            v_coarse%v(i, j, k) = real(exp(-2.8_R8P * r2), R4P)
         enddo
      enddo
   enddo
   do k = 1_I4P, NF
      z = -0.45_R8P + (real(k, R8P) - 0.5_R8P) * dxf
      do j = 1_I4P, NF
         y = -0.45_R8P + (real(j, R8P) - 0.5_R8P) * dxf
         do i = 1_I4P, NF
            x = -0.45_R8P + (real(i, R8P) - 0.5_R8P) * dxf
            r2 = x * x + y * y + z * z
            v_fine%v(i, j, k) = real(exp(-2.8_R8P * r2), R4P)
         enddo
      enddo
   enddo
   call tf%init(palette='plasma', unit_distance=0.30_R8P)
   call tf%set_piecewise([0.0_R8P, 0.12_R8P, 1.0_R8P], [0.0_R8P, 0.0_R8P, 0.55_R8P])

   call sc_loc%init(width=W, height=H, background='#0d1117', ssao=.false., shadows=.false.)
   call sc_loc%set_camera([2.6_R8P, -2.2_R8P, 1.8_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=36.0_R8P)
   if (bridge%nprocs == 1) then
      call sc_loc%add_volume(v_coarse, tf, sample_step=0.5_R8P, shade=.false., jitter=.false., &
                             use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P], amr_level=0_I4P)
      call sc_loc%add_volume(v_fine,   tf, sample_step=0.5_R8P, shade=.false., jitter=.false., &
                             use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P], amr_level=1_I4P)
   else
      if (bridge%rank == 0) call sc_loc%add_volume(v_coarse, tf, sample_step=0.5_R8P, shade=.false., jitter=.false., &
                                                   use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P], amr_level=0_I4P)
      if (bridge%rank == 1) call sc_loc%add_volume(v_fine,   tf, sample_step=0.5_R8P, shade=.false., jitter=.false., &
                                                   use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P], amr_level=1_I4P)
   endif

   call mpi_insitu_render3d(bridge, sc_loc, rgba_mpi, ios, msg)
   if (bridge%is_root()) then
      call sc_ser%init(width=W, height=H, background='#0d1117', ssao=.false., shadows=.false.)
      call sc_ser%set_camera([2.6_R8P, -2.2_R8P, 1.8_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=36.0_R8P)
      call sc_ser%add_volume(v_coarse, tf, sample_step=0.5_R8P, shade=.false., jitter=.false., &
                             use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P], amr_level=0_I4P)
      call sc_ser%add_volume(v_fine,   tf, sample_step=0.5_R8P, shade=.false., jitter=.false., &
                             use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P], amr_level=1_I4P)
      call sc_ser%render(rgba_ser, ios, msg)

      ! Non-vacuous check: verify unmasked double-counting would differ by > 10/255
      call sc_nomask%init(width=W, height=H, background='#0d1117', ssao=.false., shadows=.false.)
      call sc_nomask%set_camera([2.6_R8P, -2.2_R8P, 1.8_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=36.0_R8P)
      call sc_nomask%add_volume(v_coarse, tf, sample_step=0.5_R8P, shade=.false., jitter=.false., &
                                use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P], amr_level=0_I4P)
      call sc_nomask%add_volume(v_fine,   tf, sample_step=0.5_R8P, shade=.false., jitter=.false., &
                                use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P], amr_level=0_I4P)
      call sc_nomask%render(rgba_dbl, ios, msg)

      max_err = maxval(abs(rgba_mpi(1:3, :, :) - rgba_ser(1:3, :, :)))
      n_ok = count(maxval(abs(rgba_mpi(1:3, :, :) - rgba_ser(1:3, :, :)), dim=1) <= 1_I4P)
      dbl_diff = maxval(abs(rgba_dbl(1:3, :, :) - rgba_ser(1:3, :, :)))
      if (ios /= 0_I4P .or. max_err > 1_I4P .or. dbl_diff < 10_I4P) then
         print '(A,4I6)', 'FAIL check_mpi_nested_amr:', ios, max_err, n_ok, dbl_diff
         nfail = nfail + 1_I4P
      else
         print '(A,F7.3,A,I0,A,I0)', '  ok MPI nested 2-level AMR coarse-masking: <=1/255=', &
               100.0_R8P * real(n_ok, R8P) / real(W * H, R8P), '% max_err=', max_err, ' unmasked_err=', dbl_diff
      endif
      call sc_ser%free() ; call sc_nomask%free()
   endif
   call sc_loc%free()
   endsubroutine check_mpi_nested_amr

   pure subroutine fill_analytic_rho(lo, dx, nc, ng, fld)
   real(R8P),    intent(in)  :: lo(3), dx
   integer(I4P), intent(in)  :: nc, ng
   real(R8P),    intent(out) :: fld(nc + 2*ng, nc + 2*ng, nc + 2*ng)
   integer(I4P)              :: i, j, k
   real(R8P)                 :: x, y, z

   do k = 1_I4P, nc + 2*ng
      z = lo(3) + (real(k - ng, R8P) - 0.5_R8P) * dx
      do j = 1_I4P, nc + 2*ng
         y = lo(2) + (real(j - ng, R8P) - 0.5_R8P) * dx
         do i = 1_I4P, nc + 2*ng
            x = lo(1) + (real(i - ng, R8P) - 0.5_R8P) * dx
            fld(i, j, k) = 1.0_R8P + 0.4_R8P * sin(2.0_R8P * x) * cos(1.5_R8P * y) + 0.25_R8P * z * z
         enddo
      enddo
   enddo
   endsubroutine fill_analytic_rho
endprogram foresight_mpi_insitu_test
