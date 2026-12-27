program cb_volume_q_composite
!run cb_volume_q_composite cb_volume_q_composite
use foresight, only : isosurface_object, scene3d_object, transfer_function_object, volume_object, I4P, R4P, R8P
implicit none
integer(I4P), parameter :: N = 64_I4P
real(R8P),    parameter :: PI = acos(-1.0_R8P)
real(R8P), allocatable  :: q(:,:,:), hel(:,:,:)
real(R8P)               :: lo(3), sp(3), x, y, z, r, r_sh, g
type(isosurface_object) :: iso_q
type(volume_object)     :: vol
type(transfer_function_object) :: tf
type(scene3d_object)    :: sc
integer(I4P)            :: i, j, k, ios
character(len=:), allocatable :: msg

lo = [0.0_R8P, -2.0_R8P, -2.0_R8P]
sp = [5.0_R8P / real(N, R8P), 4.0_R8P / real(N, R8P), 4.0_R8P / real(N, R8P)]
allocate(q(N, N, N), hel(N, N, N))
call vol%init(N, N, N, lo, sp)
allocate(vol%bow_band(N, N, N))
vol%bow_band = .false.

do k = 1_I4P, N
   z = lo(3) + (real(k, R8P) - 0.5_R8P) * sp(3)
   do j = 1_I4P, N
      y = lo(2) + (real(j, R8P) - 0.5_R8P) * sp(2)
      r = hypot(y, z)
      do i = 1_I4P, N
         x = lo(1) + (real(i, R8P) - 0.5_R8P) * sp(1)
         ! Coherent hairpin/ring vortices inside the core (Q > 0.35)
         q(i, j, k) = exp(-((r - 0.45_R8P) / 0.32_R8P)**2) * &
                      (0.6_R8P + 0.55_R8P * sin(3.0_R8P * x) * cos(2.0_R8P * atan2(z, y) - 1.5_R8P * x)) * &
                      merge(1.0_R8P, 0.0_R8P, x > 0.6_R8P .and. x < 4.5_R8P)
         hel(i, j, k) = sin(2.5_R8P * x + atan2(z, y))
         ! Outer translucent conical shock envelope
         r_sh = 0.55_R8P + 0.32_R8P * x
         if (abs(r - r_sh) < 0.25_R8P) then
            g = exp(-((r - r_sh) / 0.09_R8P)**2)
            vol%v(i, j, k) = real(g, R4P)
            vol%bow_band(i, j, k) = .true.
         endif
      enddo
   enddo
enddo
call vol%to_u8(1.0_R8P, k_log=20.0_R8P)

!region render
call iso_q%extract_grid(q, lo + 0.5_R8P * sp, sp, level=0.45_R8P, color_field=hel, color_name='helicity')
call tf%set_iris_shock_preset(palette='magma', unit_distance=0.14_R8P)
call sc%init(width=960_I4P, height=560_I4P, background='#ffffff', ssao=.true.)
call sc%set_camera([-3.8_R8P, -5.2_R8P, 2.5_R8P], [2.4_R8P, 0.0_R8P, 0.0_R8P], fov_deg=30.0_R8P)
call sc%add_isosurface(iso_q, palette='coolwarm', clim=[-1.0_R8P, 1.0_R8P], specular=0.35_R8P)
call sc%add_volume(vol, tf, sample_step=0.45_R8P, shade=.true., cutaway=.true., &
                   cutaway_axis=1_I4P, cutaway_angle=100.0_R8P, cutaway_bow_only=.true.)
call sc%save('cb_volume_q_composite.png', ios, msg)
!endregion render
if (ios /= 0_I4P) error stop msg
endprogram cb_volume_q_composite
