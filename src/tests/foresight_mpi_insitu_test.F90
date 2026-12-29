!< foresight_mpi_insitu_test, verification of zero-copy CPU views, distributed 2D slices/optical, and ADAM-layout slicing.
program foresight_mpi_insitu_test
!< Verifies Step 3.1 on `-np 1, 2, 4`:
!< 1. Zero-copy CPU pointer view (`mesh%set_field_view`) matches owning `mesh%set_field` bit-for-bit at `-O2`.
!< 2. Distributed `mpi_insitu_slice` across 4 blocks partitioned over `nprocs` matches serial `slice_field` <= 1e-12.
!< 3. Distributed `mpi_insitu_oblique` across ranks matches serial `slice_oblique_field` <= 1e-12.
!< 4. Distributed `mpi_insitu_optical` (3D LOS integral) matches serial `los_field` <= 1e-12.
!< 5. Distributed ADAM-layout `mpi_insitu_slice_adam_device` (raw var + schlieren `|grad|`) matches exact analytic values.
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite
use foresight_mesh, only : mesh_object
use foresight_mesh_fields, only : los_field, slice_field, slice_oblique_field
use foresight_mesh_slice, only : mesh_oblique_plane, mesh_plane
use foresight_mpi_insitu, only : INSITU_OP_GRAD, INSITU_OP_VAR, insitu_bridge_object, mpi_insitu_oblique, &
                                 mpi_insitu_optical, mpi_insitu_slice, mpi_insitu_slice_adam_device
use mpi_f08
use penf, only : I4P, I8P, R8P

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

call bridge%free()
call MPI_Allreduce(nfail, gfail, 1, MPI_INTEGER, MPI_SUM, MPI_COMM_WORLD, ierr)
if (me == 0) then
   if (gfail /= 0_I4P) then
      print '(A,I0,A)', 'foresight_mpi_insitu_test: FAILED (', gfail, ' failures)'
   else
      print '(A,I0,A)', 'foresight_mpi_insitu_test (np=', nprocs, '): all 4 checks passed.'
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
