!< Tutorial 8.3: direct FP32 volume raycasting with Gaussian bands, gradient opacity, and self-shadows.
!run tut8_03_volume tut8_03_volume
program tut8_03_volume
use foresight, only : I4P, R8P, mesh_object, read_vtk, scene3d_object, transfer_function_object, volume_object
implicit none

real(R8P), parameter          :: PI = acos(-1.0_R8P), L = 2.0_R8P * PI
type(mesh_object)             :: mesh
type(volume_object)           :: vol
type(transfer_function_object):: tf
type(scene3d_object)          :: sc
integer(I4P)                  :: ios
character(len=:), allocatable :: msg

! 1. Load 3D mesh and pool |grad(r)| onto a uniform FP32 volume grid
call read_vtk('tut8_tgv.vti', mesh, ios, msg) ; if (ios /= 0_I4P) error stop msg
call vol%pool_mesh(mesh, 'grad(r)', [0.0_R8P, 0.0_R8P, 0.0_R8P], [L, L, L], &
                   [L / 40.0_R8P, L / 40.0_R8P, L / 40.0_R8P], ios, msg, mode='max')
if (ios /= 0_I4P) error stop msg

! 2. Build a crisp two-band Gaussian transfer function (center, peak, width)
call tf%init(palette='inferno', unit_distance=0.28_R8P)
call tf%set_piecewise([0.0_R8P, 0.15_R8P, 1.0_R8P], [0.0_R8P, 0.0_R8P, 0.45_R8P])
call tf%add_gaussian_band(center=0.45_R8P, peak=0.55_R8P, width=0.09_R8P)
call tf%add_gaussian_band(center=0.82_R8P, peak=0.85_R8P, width=0.08_R8P)

! 3. Raycast continuous FP32 volume with gradient-opacity modulation & volumetric self-shadows
call sc%init(width=900_I4P, height=560_I4P, background='#0b1120', ssao=.false.)
call sc%set_camera([12.5_R8P, -10.5_R8P, 7.5_R8P], [PI, PI, PI], fov_deg=32.0_R8P)
call sc%set_key_light([-0.6_R8P, 0.5_R8P, 0.65_R8P])
call sc%add_volume(vol, tf, sample_step=0.45_R8P, use_fp32=.true., v_range=[0.0_R8P, 0.22_R8P], &
                   grad_opacity=0.45_R8P, vol_shadows=.true., vol_shadow_strength=0.55_R8P, &
                   scattering_g=0.42_R8P)
call sc%set_title('FP32 Volume Raycasting: Gaussian Bands + Grad-Opacity + Self-Shadows')
call sc%add_colorbar(palette='inferno', clim=[0.0_R8P, 0.22_R8P], label='|grad(r)|', position='right')
call sc%set_triad(.true., corner='bottom-left', size_px=42.0_R8P)

call sc%save('tut8_03_volume.png', iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
endprogram tut8_03_volume
