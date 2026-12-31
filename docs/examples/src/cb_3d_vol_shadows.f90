!< Cookbook example: Volumetric self-shadowing, opaque-to-volume shadow shafts, and Henyey-Greenstein scattering.
!run cb_3d_vol_shadows cb_3d_vol_shadows
program cb_3d_vol_shadows
use foresight, only : I4P, R4P, R8P, isosurface_object, scene3d_object, transfer_function_object, volume_object

implicit none
integer(I4P), parameter :: NX = 96_I4P, NY = 96_I4P, NZ = 80_I4P
integer(I4P), parameter :: NB = 36_I4P
real(R8P)               :: f_sph(NB, NB, NB), blo(3), bsp(3), vlo(3), vsp(3)
real(R8P)               :: x, y, z, r_c, r_p, puff1, puff2, puff3, turb, val
integer(I4P)            :: i, j, k, ios
character(len=:), allocatable :: msg
type(isosurface_object)        :: occluder
type(volume_object)            :: vol_plume
type(transfer_function_object) :: tf_plume
type(scene3d_object)           :: sc

! Opaque metallic sphere positioned on the upper-left light side casting a crisp shadow tunnel into the plume
blo = [-1.45_R8P, -0.60_R8P, 0.05_R8P]
bsp = [0.90_R8P / real(NB - 1_I4P, R8P), 0.90_R8P / real(NB - 1_I4P, R8P), 0.90_R8P / real(NB - 1_I4P, R8P)]
do k = 1_I4P, NB
   z = blo(3) + real(k - 1_I4P, R8P) * bsp(3)
   do j = 1_I4P, NB
      y = blo(2) + real(j - 1_I4P, R8P) * bsp(2)
      do i = 1_I4P, NB
         x = blo(1) + real(i - 1_I4P, R8P) * bsp(1)
         f_sph(i, j, k) = 0.34_R8P - sqrt((x + 1.00_R8P)**2 + (y + 0.15_R8P)**2 + (z - 0.50_R8P)**2)
      enddo
   enddo
enddo
call occluder%extract_grid(f_sph, blo, bsp, 0.0_R8P)

! Turbulent billowing buoyant plume cloud with crisp multi-scale self-shadowed folds
vlo = [-1.60_R8P, -1.55_R8P, -1.25_R8P]
vsp = [3.60_R8P / real(NX, R8P), 3.10_R8P / real(NY, R8P), 2.50_R8P / real(NZ, R8P)]
call vol_plume%init(NX, NY, NZ, vlo, vsp)
do k = 1_I4P, NZ
   z = vlo(3) + (real(k, R8P) - 0.5_R8P) * vsp(3)
   do j = 1_I4P, NY
      y = vlo(2) + (real(j, R8P) - 0.5_R8P) * vsp(2)
      do i = 1_I4P, NX
         x = vlo(1) + (real(i, R8P) - 0.5_R8P) * vsp(1)
         r_c = sqrt((x - 0.25_R8P)**2 + y * y + (z - 0.05_R8P)**2)
         puff1 = exp(-((x - 0.02_R8P)**2 + (y + 0.15_R8P)**2 + (z - 0.28_R8P)**2) / 0.52_R8P)
         puff2 = 0.96_R8P * exp(-((x - 0.72_R8P)**2 + (y - 0.18_R8P)**2 + (z + 0.12_R8P)**2) / 0.50_R8P)
         puff3 = 0.92_R8P * exp(-((x + 0.16_R8P)**2 + (y - 0.30_R8P)**2 + (z + 0.32_R8P)**2) / 0.44_R8P)
         turb = 0.19_R8P * sin(5.2_R8P * x + 1.2_R8P * y) * cos(4.6_R8P * y - 1.4_R8P * z) * sin(4.8_R8P * z + 0.8_R8P * x) &
              + 0.11_R8P * sin(10.2_R8P * x - 3.4_R8P * z) * cos(9.4_R8P * y + 2.8_R8P * x)
         r_p = max(puff1, max(puff2, puff3)) + turb * exp(-0.35_R8P * r_c * r_c)
         val = min(1.0_R8P, max(0.0_R8P, (r_p - 0.28_R8P) / 0.52_R8P))
         vol_plume%v(i, j, k) = real(val, R4P)
      enddo
   enddo
enddo

!region vol_shadows
call tf_plume%init(palette='gray', unit_distance=0.42_R8P)
call tf_plume%set_piecewise([0.0_R8P, 0.08_R8P, 0.32_R8P, 0.72_R8P, 1.0_R8P], &
                            [0.0_R8P, 0.0_R8P, 0.42_R8P, 0.82_R8P, 0.95_R8P])
! Warm sunlit cloud scatterer albedo so 100% of tonal relief comes from 3D T_light shadows + HG scattering
tf_plume%lut_rgb(1, :) = 0.98_R4P
tf_plume%lut_rgb(2, :) = 0.93_R4P
tf_plume%lut_rgb(3, :) = 0.84_R4P

call sc%init(width=960_I4P, height=640_I4P, background='#0d1524', ssao=.true., ssaa=.false., shadows=.true.)
call sc%set_camera([0.25_R8P, -4.45_R8P, 1.15_R8P], [0.05_R8P, 0.0_R8P, 0.05_R8P], fov_deg=34.0_R8P)
call sc%set_key_light([-0.82_R8P, 0.36_R8P, 0.44_R8P])
call sc%set_triad(on=.true., corner='bottom-left', size_px=46.0_R8P)
call sc%add_isosurface(occluder, color='#94a3b8', ambient=0.25_R8P, diffuse=0.70_R8P, specular=0.45_R8P)
call sc%add_volume(vol_plume, tf_plume, sample_step=0.28_R8P, shade=.false., use_fp32=.true., &
                   v_range=[0.0_R8P, 1.0_R8P], vol_shadows=.true., vol_shadow_strength=0.88_R8P, &
                   scattering_g=0.48_R8P)
call sc%save('cb_3d_vol_shadows.png', iostat=ios, iomsg=msg)
!endregion vol_shadows
if (ios /= 0_I4P) error stop msg
endprogram cb_3d_vol_shadows
