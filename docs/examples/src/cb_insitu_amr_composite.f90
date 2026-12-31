!run cb_insitu_amr_composite cb_insitu_amr_composite
program cb_insitu_amr_composite
!< Cookbook: 2-level nested AMR (coarse level 0 + fine level 1 core) + overlapping Beer-Lambert volume composite.
use foresight, only : I4P, R4P, R8P, scene3d_object, surface_object, transfer_function_object, volume_object

implicit none
integer(I4P), parameter        :: NC = 48_I4P, NF = 64_I4P
type(volume_object)            :: v_coarse, v_fine, v_plume
type(transfer_function_object) :: tf_amr, tf_plume
type(scene3d_object)           :: sc
real(R8P)                      :: dxc, dxf, x, y, z, r, r2, v_val
integer(I4P)                   :: i, j, k, ios
character(len=:), allocatable  :: msg

dxc = 2.4_R8P / real(NC, R8P)
dxf = 1.0_R8P / real(NF, R8P)
call v_coarse%init(NC, NC, NC, [-1.2_R8P, -1.2_R8P, -1.2_R8P], [dxc, dxc, dxc])
call v_fine%init(NF, NF, NF,   [-0.5_R8P, -0.5_R8P, -0.5_R8P], [dxf, dxf, dxf])
call v_plume%init(NC, NC, NC,  [-1.2_R8P, -1.2_R8P, -1.2_R8P], [dxc, dxc, dxc])

do k = 1_I4P, NC
   z = -1.2_R8P + (real(k, R8P) - 0.5_R8P) * dxc
   do j = 1_I4P, NC
      y = -1.2_R8P + (real(j, R8P) - 0.5_R8P) * dxc
      do i = 1_I4P, NC
         x = -1.2_R8P + (real(i, R8P) - 0.5_R8P) * dxc
         r = sqrt(x * x + y * y + z * z)
         v_coarse%v(i, j, k) = real(exp(-12.0_R8P * (r - 0.85_R8P)**2), R4P)
         r2 = (x - 0.15_R8P)**2 + (y + 0.12_R8P)**2 + (z * 0.6_R8P)**2
         v_plume%v(i, j, k)  = real(0.85_R8P * exp(-4.5_R8P * r2), R4P)
      enddo
   enddo
enddo
do k = 1_I4P, NF
   z = -0.5_R8P + (real(k, R8P) - 0.5_R8P) * dxf
   do j = 1_I4P, NF
      y = -0.5_R8P + (real(j, R8P) - 0.5_R8P) * dxf
      do i = 1_I4P, NF
         x = -0.5_R8P + (real(i, R8P) - 0.5_R8P) * dxf
         r = sqrt(x * x + y * y + z * z)
         v_val = exp(-28.0_R8P * (r - 0.30_R8P - 0.05_R8P * sin(6.0_R8P * x) * cos(6.0_R8P * y))**2)
         v_fine%v(i, j, k) = real(v_val, R4P)
      enddo
   enddo
enddo

call tf_amr%init(palette='inferno', unit_distance=0.14_R8P)
call tf_amr%set_piecewise([0.0_R8P, 0.14_R8P, 0.55_R8P, 1.0_R8P], [0.0_R8P, 0.0_R8P, 0.42_R8P, 0.90_R8P])
call tf_plume%init(palette='viridis', unit_distance=0.22_R8P)
call tf_plume%set_piecewise([0.0_R8P, 0.18_R8P, 0.65_R8P, 1.0_R8P], [0.0_R8P, 0.0_R8P, 0.28_R8P, 0.65_R8P])

!region amr
call sc%init(width=800_I4P, height=560_I4P, background='#0f172a', ssao=.false.)
call sc%set_camera([2.9_R8P, -2.5_R8P, 1.9_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=35.0_R8P)
! Coarse level-0 outer shock + fine level-1 refined core (automatically masks coarse inside [-0.5, 0.5]^3)
call sc%add_volume(v_coarse, tf_amr, sample_step=0.45_R8P, use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P], &
                   cutaway=.true., cutaway_angle=85.0_R8P, cutaway_bow_only=.false., amr_level=0_I4P)
call sc%add_volume(v_fine,   tf_amr, sample_step=0.40_R8P, use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P], &
                   amr_level=1_I4P)
! Overlapping secondary scalar plume composited via order-invariant additive Beer-Lambert optical-depth mixing
call sc%add_volume(v_plume,  tf_plume, sample_step=0.45_R8P, use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P], &
                   amr_level=0_I4P)
call sc%set_axes_box(on=.true., bmin=[-1.2_R8P, -1.2_R8P, -1.2_R8P], bmax=[1.2_R8P, 1.2_R8P, 1.2_R8P], &
                     color='#94a3b8')
call sc%set_triad(on=.true., corner='bl', size_px=54.0_R8P)
call sc%save('cb_insitu_amr_composite.png', ios, msg)
!endregion amr
call sc%free()
if (ios /= 0_I4P) error stop msg
endprogram cb_insitu_amr_composite
