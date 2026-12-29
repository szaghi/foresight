!< foresight_insitu_device_kernels, FUNDAL GPU-resident ADAM-layout block slicing & derived-field extraction kernels.

#include "fundal.H"

module foresight_insitu_device_kernels
!< foresight_insitu_device_kernels, FUNDAL GPU-resident ADAM-layout block slicing & derived-field extraction kernels.
!<
!< Enables zero-full-3D-copy in-situ extraction directly from ADAM FNL's GPU-resident block-structured device arrays:
!< `q_gpu(nb, 1-ngc:ni+ngc, 1-ngc:nj+ngc, 1-ngc:nk+ngc, nv)` (passed via explicit 1-based extents `(nb, nsi, nsj, nsk, nv)`
!< with `ngc` passed as an integer scalar, obeying `szaghi/FUNDAL#13` and `CLAUDE-gpu.md` explicit-bounds rules).
!<
!< Supports paired OpenACC (`DEV_OAC`), OpenMP target (`DEV_OMP`), and compile-time CPU fallback:
!< - `INSITU_OP_VAR`  (0): raw conservative/primitive component `var_id`.
!< - `INSITU_OP_GRAD` (1): central-difference gradient magnitude `|grad(var_id)|` (numerical schlieren).
!< - `INSITU_OP_LAPL` (2): 7-point 3D Laplacian `laplacian(var_id)` (numerical shadowgraph).
!< - `INSITU_OP_VMAG` (3): vector magnitude `sqrt(q(v)^2 + q(v+1)^2 + q(v+2)^2)` (speed / vorticity magnitude).
!< Only the compact 2D `(nu, nv_pix)` slice buffer is transferred from device to host — zero 3D D2H field transfer!
use foresight_gpu, only : gpu_init, gpu_is_available, gpu_sync
use fundal, only : dev_alloc, dev_free, dev_memcpy_from_device, dev_memcpy_to_device, mydev
use penf, only : I4P, R4P, R8P

implicit none
private
public :: INSITU_OP_GRAD
public :: INSITU_OP_LAPL
public :: INSITU_OP_VAR
public :: INSITU_OP_VMAG
public :: slice_adam_device_blocks
public :: slice_adam_device_dev

integer(I4P), parameter :: INSITU_OP_VAR  = 0_I4P !< Raw variable `q(..., var_id)`.
integer(I4P), parameter :: INSITU_OP_GRAD = 1_I4P !< Central-difference gradient magnitude `|grad(var_id)|`.
integer(I4P), parameter :: INSITU_OP_LAPL = 2_I4P !< 7-point 3D Laplacian `laplacian(var_id)`.
integer(I4P), parameter :: INSITU_OP_VMAG = 3_I4P !< 3-component vector magnitude from `var_id..var_id+2`.

contains
   subroutine slice_adam_device_blocks(nb, ni, nj, nk, ngc, nv, q_dev, bmin, dxyz, normal, position, &
                                       lo2, hi2, nu, nv_pix, vals_2d, valid_2d, var_id, op_id, q_on_device)
   !< Extract a 2D slice from ADAM-layout blocks `q_dev(nb, 1-ngc:ni+ngc, 1-ngc:nj+ngc, 1-ngc:nk+ngc, nv)` directly on
   !< GPU (if `q_on_device=.true.` and GPU backend active) or CPU fallback, downloading only the compact `(nu, nv_pix)` 2D
   !< slice buffer.
   integer(I4P), intent(in)           :: nb, ni, nj, nk, ngc, nv
   real(R8P),    intent(in), target   :: q_dev(nb, ni + 2_I4P * ngc, nj + 2_I4P * ngc, nk + 2_I4P * ngc, nv)
   real(R8P),    intent(in), target   :: bmin(3, nb), dxyz(3, nb)
   integer(I4P), intent(in)           :: normal, nu, nv_pix, var_id
   real(R8P),    intent(in)           :: position, lo2(2), hi2(2)
   real(R8P),    intent(out), target  :: vals_2d(nu, nv_pix)
   integer(I4P), intent(out), target  :: valid_2d(nu, nv_pix)
   integer(I4P), intent(in), optional :: op_id
   logical,      intent(in), optional :: q_on_device

   integer(I4P)          :: nsi, nsj, nsk, op, ierr
   logical               :: on_dev
   real(R4P), target     :: bmin4(3, nb), dxyz4(3, nb)
   real(R4P), allocatable, target :: vals4(:,:)
   real(R4P),    pointer :: bmin_d(:,:) => null(), dxyz_d(:,:) => null(), s_d(:,:) => null()
   integer(I4P), pointer :: v_d(:,:) => null()
   real(R8P),    pointer :: q_tmp(:,:,:,:,:) => null()

   vals_2d = 0.0_R8P ; valid_2d = 0_I4P
   if (nb < 1_I4P .or. nu < 1_I4P .or. nv_pix < 1_I4P) return
   op = INSITU_OP_VAR ; if (present(op_id)) op = op_id
   on_dev = gpu_is_available()
   if (present(q_on_device)) on_dev = q_on_device .and. gpu_is_available()

   nsi = ni + 2_I4P * ngc ; nsj = nj + 2_I4P * ngc ; nsk = nk + 2_I4P * ngc
   bmin4 = real(bmin, R4P)
   dxyz4 = real(dxyz, R4P)
   allocate(vals4(nu, nv_pix))
   vals4 = 0.0_R4P

   if (gpu_is_available()) then
      call gpu_init()
      call dev_alloc(fptr_dev=bmin_d, ubounds=[3_I4P, nb],     ierr=ierr, label='ins_bmin')
      call dev_alloc(fptr_dev=dxyz_d, ubounds=[3_I4P, nb],     ierr=ierr, label='ins_dxyz')
      call dev_alloc(fptr_dev=s_d,    ubounds=[nu, nv_pix],    ierr=ierr, label='ins_s2d')
      call dev_alloc(fptr_dev=v_d,    ubounds=[nu, nv_pix],    ierr=ierr, label='ins_v2d')
      if (ierr /= 0_I4P) goto 900
      call dev_memcpy_to_device(dst=bmin_d, src=bmin4, ierr=ierr)
      call dev_memcpy_to_device(dst=dxyz_d, src=dxyz4, ierr=ierr)
      if (on_dev) then
         call slice_adam_device_dev(nb, ni, nj, nk, ngc, nsi, nsj, nsk, nv, nu, nv_pix, &
                                    q_dev, bmin_d, dxyz_d, s_d, v_d, normal, real(position, R4P), &
                                    real(lo2(1), R4P), real(lo2(2), R4P), real(hi2(1), R4P), real(hi2(2), R4P), &
                                    var_id, op)
      else
         call dev_alloc(fptr_dev=q_tmp, ubounds=[nb, nsi, nsj, nsk, nv], ierr=ierr, label='ins_qtmp')
         if (ierr /= 0_I4P) goto 900
         call dev_memcpy_to_device(dst=q_tmp, src=q_dev, ierr=ierr)
         call slice_adam_device_dev(nb, ni, nj, nk, ngc, nsi, nsj, nsk, nv, nu, nv_pix, &
                                    q_tmp, bmin_d, dxyz_d, s_d, v_d, normal, real(position, R4P), &
                                    real(lo2(1), R4P), real(lo2(2), R4P), real(hi2(1), R4P), real(hi2(2), R4P), &
                                    var_id, op)
      endif
      call gpu_sync()
      call dev_memcpy_from_device(dst=vals4,    src=s_d, ierr=ierr)
      call dev_memcpy_from_device(dst=valid_2d, src=v_d, ierr=ierr)
      vals_2d = real(vals4, R8P)
   else
      call slice_adam_device_dev(nb, ni, nj, nk, ngc, nsi, nsj, nsk, nv, nu, nv_pix, &
                                 q_dev, bmin4, dxyz4, vals4, valid_2d, normal, real(position, R4P), &
                                 real(lo2(1), R4P), real(lo2(2), R4P), real(hi2(1), R4P), real(hi2(2), R4P), &
                                 var_id, op)
      vals_2d = real(vals4, R8P)
   endif

900 continue
   if (associated(bmin_d)) call dev_free(bmin_d, mydev)
   if (associated(dxyz_d)) call dev_free(dxyz_d, mydev)
   if (associated(s_d))    call dev_free(s_d, mydev)
   if (associated(v_d))    call dev_free(v_d, mydev)
   if (associated(q_tmp))  call dev_free(q_tmp, mydev)
   endsubroutine slice_adam_device_blocks

   subroutine slice_adam_device_dev(nb, ni, nj, nk, ngc, nsi, nsj, nsk, nv, nu, nv_pix, &
                                    q_dev, bmin_dev, dxyz_dev, slice_dev, valid_dev, normal, pos, &
                                    u_lo, v_lo, u_hi, v_hi, var_id, op_id)
   !< FUNDAL device kernel: sample a 2D slice `(nu, nv_pix)` directly from ADAM GPU-resident `q_dev(nb,nsi,nsj,nsk,nv)`.
   integer(I4P), intent(in)  :: nb, ni, nj, nk, ngc, nsi, nsj, nsk, nv, nu, nv_pix, normal, var_id, op_id
   real(R8P),    intent(in)  :: q_dev(nb, nsi, nsj, nsk, nv)
   real(R4P),    intent(in)  :: bmin_dev(3, nb), dxyz_dev(3, nb)
   real(R4P),    intent(out) :: slice_dev(nu, nv_pix)
   integer(I4P), intent(out) :: valid_dev(nu, nv_pix)
   real(R4P),    intent(in)  :: pos, u_lo, v_lo, u_hi, v_hi

   integer(I4P) :: iu, iv, b, ii, jj, kk, im, ip, jm, jp, km, kp, v1, v2, v3, found
   real(R4P)    :: du, dv, cu, cv, px, py, pz, x0, y0, z0, dx, dy, dz, x1, y1, z1
   real(R4P)    :: val, gx, gy, gz, lap, u1, u2, u3, q0

   du = (u_hi - u_lo) / real(max(nu, 1_I4P), R4P)
   dv = (v_hi - v_lo) / real(max(nv_pix, 1_I4P), R4P)
   v1 = min(max(var_id, 1_I4P), nv)
   v2 = min(v1 + 1_I4P, nv)
   v3 = min(v1 + 2_I4P, nv)

   !$acc parallel loop independent gang vector collapse(2) &
   !$acc DEVICEVAR(q_dev, bmin_dev, dxyz_dev, slice_dev, valid_dev)
   !$omp OMPLOOP collapse(2) &
   !$omp private(b, ii, jj, kk, im, ip, jm, jp, km, kp, found, cu, cv, px, py, pz, &
   !$omp         x0, y0, z0, dx, dy, dz, x1, y1, z1, val, gx, gy, gz, lap, u1, u2, u3, q0) &
   !$omp DEVICEPTR(q_dev, bmin_dev, dxyz_dev, slice_dev, valid_dev)
   do iv = 1_I4P, nv_pix
      do iu = 1_I4P, nu
         cu = u_lo + (real(iu, R4P) - 0.5_R4P) * du
         cv = v_lo + (real(iv, R4P) - 0.5_R4P) * dv
         if (normal == 1_I4P) then
            px = pos ; py = cu ; pz = cv
         elseif (normal == 2_I4P) then
            px = cu ; py = pos ; pz = cv
         else
            px = cu ; py = cv ; pz = pos
         endif

         found = 0_I4P
         val = 0.0_R4P
         do b = 1_I4P, nb
            x0 = bmin_dev(1, b) ; y0 = bmin_dev(2, b) ; z0 = bmin_dev(3, b)
            dx = dxyz_dev(1, b) ; dy = dxyz_dev(2, b) ; dz = dxyz_dev(3, b)
            x1 = x0 + real(ni, R4P) * dx
            y1 = y0 + real(nj, R4P) * dy
            z1 = z0 + real(nk, R4P) * dz
            if (px >= x0 .and. px <= x1 .and. py >= y0 .and. py <= y1 .and. pz >= z0 .and. pz <= z1) then
               ii = min(max(int(floor((px - x0) / dx), I4P) + 1_I4P, 1_I4P), ni) + ngc
               jj = min(max(int(floor((py - y0) / dy), I4P) + 1_I4P, 1_I4P), nj) + ngc
               kk = min(max(int(floor((pz - z0) / dz), I4P) + 1_I4P, 1_I4P), nk) + ngc
               if (op_id == INSITU_OP_VAR) then
                  val = real(q_dev(b, ii, jj, kk, v1), R4P)
               elseif (op_id == INSITU_OP_GRAD) then
                  im = max(1_I4P, ii - 1_I4P) ; ip = min(nsi, ii + 1_I4P)
                  jm = max(1_I4P, jj - 1_I4P) ; jp = min(nsj, jj + 1_I4P)
                  km = max(1_I4P, kk - 1_I4P) ; kp = min(nsk, kk + 1_I4P)
                  gx = real(q_dev(b, ip, jj, kk, v1) - q_dev(b, im, jj, kk, v1), R4P) / (real(max(ip - im, 1_I4P), R4P) * dx)
                  gy = real(q_dev(b, ii, jp, kk, v1) - q_dev(b, ii, jm, kk, v1), R4P) / (real(max(jp - jm, 1_I4P), R4P) * dy)
                  gz = real(q_dev(b, ii, jj, kp, v1) - q_dev(b, ii, jj, km, v1), R4P) / (real(max(kp - km, 1_I4P), R4P) * dz)
                  val = sqrt(gx * gx + gy * gy + gz * gz)
               elseif (op_id == INSITU_OP_LAPL) then
                  im = max(1_I4P, ii - 1_I4P) ; ip = min(nsi, ii + 1_I4P)
                  jm = max(1_I4P, jj - 1_I4P) ; jp = min(nsj, jj + 1_I4P)
                  km = max(1_I4P, kk - 1_I4P) ; kp = min(nsk, kk + 1_I4P)
                  q0 = real(q_dev(b, ii, jj, kk, v1), R4P)
                  lap = (real(q_dev(b, ip, jj, kk, v1), R4P) - 2.0_R4P * q0 + real(q_dev(b, im, jj, kk, v1), R4P)) / (dx * dx) + &
                        (real(q_dev(b, ii, jp, kk, v1), R4P) - 2.0_R4P * q0 + real(q_dev(b, ii, jm, kk, v1), R4P)) / (dy * dy) + &
                        (real(q_dev(b, ii, jj, kp, v1), R4P) - 2.0_R4P * q0 + real(q_dev(b, ii, jj, km, v1), R4P)) / (dz * dz)
                  val = lap
               else
                  u1 = real(q_dev(b, ii, jj, kk, v1), R4P)
                  u2 = real(q_dev(b, ii, jj, kk, v2), R4P)
                  u3 = real(q_dev(b, ii, jj, kk, v3), R4P)
                  val = sqrt(u1 * u1 + u2 * u2 + u3 * u3)
               endif
               found = 1_I4P
               exit
            endif
         enddo
         slice_dev(iu, iv) = val
         valid_dev(iu, iv) = found
      enddo
   enddo
   endsubroutine slice_adam_device_dev
endmodule foresight_insitu_device_kernels
