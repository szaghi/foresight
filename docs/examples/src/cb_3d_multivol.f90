!< Cookbook example: Simultaneous dual-volume FP32 raycasting (supersonic bow shock + ionized wake plume) with opaque capsule.
!run cb_3d_multivol cb_3d_multivol
program cb_3d_multivol
use foresight, only : I4P, R4P, R8P, isosurface_object, scene3d_object, transfer_function_object, volume_object

implicit none
integer(I4P), parameter :: NX = 112_I4P, NY = 80_I4P, NZ = 80_I4P
integer(I4P), parameter :: NB = 44_I4P
real(R8P)               :: f_body(NB, NB, NB), blo(3), bsp(3)
real(R8P)               :: vlo(3), vsp(3), x, y, z, r_cyl, r_sh, s_sh, r_wk, w_core, w_ring
integer(I4P)            :: i, j, k, ios
character(len=:), allocatable :: msg
type(isosurface_object)        :: capsule
type(volume_object)            :: vol_shock, vol_wake
type(transfer_function_object) :: tf_shock, tf_wake
type(scene3d_object)           :: sc

! Opaque blunt reentry capsule (rounded nose at x = -0.35, conical skirt to x = +0.55)
blo = [-0.65_R8P, -0.75_R8P, -0.75_R8P]
bsp = [1.45_R8P / real(NB - 1_I4P, R8P), 1.50_R8P / real(NB - 1_I4P, R8P), 1.50_R8P / real(NB - 1_I4P, R8P)]
do k = 1_I4P, NB
   z = blo(3) + real(k - 1_I4P, R8P) * bsp(3)
   do j = 1_I4P, NB
      y = blo(2) + real(j - 1_I4P, R8P) * bsp(2)
      r_cyl = hypot(y, z)
      do i = 1_I4P, NB
         x = blo(1) + real(i - 1_I4P, R8P) * bsp(1)
         ! Smooth super-ellipsoidal nose + flared heat-shield + flat backplate
         if (x < 0.0_R8P) then
            f_body(i, j, k) = 1.0_R8P - ((x / 0.42_R8P)**2 + (r_cyl / 0.46_R8P)**2)
         elseif (x <= 0.48_R8P) then
            f_body(i, j, k) = (0.46_R8P - 0.14_R8P * (x / 0.48_R8P)) - r_cyl
         else
            f_body(i, j, k) = min((0.32_R8P - r_cyl), (0.48_R8P - x))
         endif
      enddo
   enddo
enddo
call capsule%extract_grid(f_body, blo, bsp, 0.0_R8P)

! Volume 1: continuous FP32 detached bow shock shell (paraboloid ahead of nose, sweeping back)
! Volume 2: continuous FP32 overlapping hot/ionized wake & recirculation shear plume
vlo = [-1.20_R8P, -1.55_R8P, -1.55_R8P]
vsp = [3.60_R8P / real(NX, R8P), 3.10_R8P / real(NY, R8P), 3.10_R8P / real(NZ, R8P)]
call vol_shock%init(NX, NY, NZ, vlo, vsp)
call vol_wake%init(NX, NY, NZ, vlo, vsp)
do k = 1_I4P, NZ
   z = vlo(3) + (real(k, R8P) - 0.5_R8P) * vsp(3)
   do j = 1_I4P, NY
      y = vlo(2) + (real(j, R8P) - 0.5_R8P) * vsp(2)
      r_cyl = hypot(y, z)
      do i = 1_I4P, NX
         x = vlo(1) + (real(i, R8P) - 0.5_R8P) * vsp(1)
         ! Detached hyperbolic bow shock envelope x_s(r) = -0.68 + 0.52 * r^2
         s_sh = x - (-0.68_R8P + 0.52_R8P * r_cyl * r_cyl)
         if (x >= -0.82_R8P .and. x <= 1.85_R8P) then
            r_sh = exp(-((s_sh - 0.08_R8P) / 0.11_R8P)**2) * exp(-0.18_R8P * max(0.0_R8P, x + 0.68_R8P)) &
                 + 0.45_R8P * exp(-((s_sh - 0.34_R8P) / 0.16_R8P)**2) * exp(-0.45_R8P * max(0.0_R8P, x + 0.50_R8P))
            vol_shock%v(i, j, k) = real(min(1.0_R8P, max(0.0_R8P, r_sh)), R4P)
         else
            vol_shock%v(i, j, k) = 0.0_R4P
         endif
         ! Overlapping wake shear layer & recirculation core starting at shoulder x = -0.05
         if (x >= -0.10_R8P .and. x <= 2.35_R8P) then
            r_wk = 0.36_R8P + 0.18_R8P * max(0.0_R8P, x - 0.35_R8P) + 0.05_R8P * sin(3.6_R8P * x)
            w_core = 0.85_R8P * exp(-(r_cyl / (0.28_R8P + 0.12_R8P * max(0.0_R8P, x - 0.35_R8P)))**2) * &
                     exp(-((x - 0.72_R8P) / 0.68_R8P)**2)
            w_ring = 0.72_R8P * exp(-((r_cyl - r_wk) / 0.14_R8P)**2) * &
                     (1.0_R8P - exp(-max(0.0_R8P, x + 0.08_R8P) / 0.25_R8P)) * &
                     exp(-0.55_R8P * max(0.0_R8P, x - 0.45_R8P))
            vol_wake%v(i, j, k) = real(min(1.0_R8P, max(0.0_R8P, max(w_core, w_ring))), R4P)
         else
            vol_wake%v(i, j, k) = 0.0_R4P
         endif
      enddo
   enddo
enddo

!region multivol
call tf_shock%init(palette='inferno', unit_distance=0.22_R8P)
call tf_shock%set_piecewise([0.0_R8P, 0.14_R8P, 1.0_R8P], [0.0_R8P, 0.0_R8P, 0.10_R8P])
call tf_shock%add_gaussian_band(center=0.45_R8P, peak=0.26_R8P, width=0.11_R8P)
call tf_shock%add_gaussian_band(center=0.82_R8P, peak=0.78_R8P, width=0.13_R8P)

call tf_wake%init(palette='oslo', unit_distance=0.22_R8P)
call tf_wake%set_piecewise([0.0_R8P, 0.16_R8P, 0.48_R8P, 1.0_R8P], [0.0_R8P, 0.0_R8P, 0.34_R8P, 0.80_R8P])

call sc%init(width=960_I4P, height=640_I4P, background='#0b1018', ssao=.true., ssaa=.false.)
call sc%set_camera([3.2_R8P, -5.0_R8P, 2.4_R8P], [0.35_R8P, 0.0_R8P, 0.0_R8P], fov_deg=34.0_R8P)
call sc%set_triad(on=.true., corner='bottom-left', size_px=48.0_R8P)
call sc%set_scalebar(on=.true., length=1.0_R8P, unit='D', corner='bottom-right')
call sc%add_isosurface(capsule, color='#a6b3c2', ambient=0.35_R8P, diffuse=0.65_R8P, specular=0.45_R8P)
call sc%add_volume(vol_shock, tf_shock, sample_step=0.28_R8P, use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P], &
                   cutaway=.true., cutaway_axis=1_I4P, cutaway_angle=105.0_R8P, cutaway_bow_only=.false.)
call sc%add_volume(vol_wake, tf_wake, sample_step=0.28_R8P, use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P])
call sc%save('cb_3d_multivol.png', iostat=ios, iomsg=msg)
!endregion multivol
if (ios /= 0_I4P) error stop msg
endprogram cb_3d_multivol
