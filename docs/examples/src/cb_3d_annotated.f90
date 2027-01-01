!< Cookbook example: annotated 3D Taylor-Green Q-criterion isosurface with bounding-box axes, triad, and scale bar.
!run cb_3d_annotated cb_3d_annotated
program cb_3d_annotated
use foresight, only : I4P, R8P, isosurface_object, mesh_object, mesh_plane, scene3d_object, slice_field
implicit none

integer(I4P), parameter :: NX = 40_I4P, NY = 40_I4P, NZ = 40_I4P
real(R8P),    parameter :: PI = acos(-1.0_R8P), L = 2.0_R8P * PI
type(mesh_object)       :: mesh
type(isosurface_object) :: q_iso
type(mesh_plane)        :: floor_pl
type(scene3d_object)    :: sc
real(R8P), allocatable  :: u(:,:,:), v(:,:,:), w(:,:,:)
real(R8P)               :: dx, dy, dz, x, y, z
integer(I4P)            :: i, j, k, ios
character(len=:), allocatable :: msg

dx = L / real(NX, R8P) ; dy = L / real(NY, R8P) ; dz = L / real(NZ, R8P)
call mesh%init(1_I4P, ['u', 'v', 'w'])
call mesh%set_block(1_I4P, 'tgv', [0.0_R8P, 0.0_R8P, 0.0_R8P], [dx, dy, dz], [NX, NY, NZ], iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
allocate(u(NX, NY, NZ), v(NX, NY, NZ), w(NX, NY, NZ))
do k = 1_I4P, NZ
   z = (real(k, R8P) - 0.5_R8P) * dz
   do j = 1_I4P, NY
      y = (real(j, R8P) - 0.5_R8P) * dy
      do i = 1_I4P, NX
         x = (real(i, R8P) - 0.5_R8P) * dx
         u(i, j, k) =  sin(x) * cos(y) * cos(z)
         v(i, j, k) = -cos(x) * sin(y) * cos(z)
         w(i, j, k) =  0.20_R8P * sin(2.0_R8P * z) * sin(x) * sin(y)
      enddo
   enddo
enddo
call mesh%set_field(1_I4P, 'u', u, iostat=ios, iomsg=msg) ; if (ios /= 0_I4P) error stop msg
call mesh%set_field(1_I4P, 'v', v, iostat=ios, iomsg=msg) ; if (ios /= 0_I4P) error stop msg
call mesh%set_field(1_I4P, 'w', w, iostat=ios, iomsg=msg) ; if (ios /= 0_I4P) error stop msg

call q_iso%extract_mesh(mesh, 'q_criterion(u,v,w)', level=0.22_R8P, iostat=ios, iomsg=msg, &
                        color_expr='helicity(u,v,w)', color_name='helicity')
if (ios /= 0_I4P) error stop msg
call slice_field(mesh, 'vorticity(u,v,w)', floor_pl, normal=3_I4P, position=0.08_R8P, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg

!region annotate
call sc%init(width=960_I4P, height=640_I4P, background='#f8fafc', ssao=.true., ssao_strength=0.40_R8P, ssaa=.true.)
call sc%set_camera([14.2_R8P, -12.6_R8P, 9.2_R8P], [PI, PI, PI], fov_deg=34.0_R8P)
call sc%set_shadows(.true., size=1024_I4P, bias=0.004_R8P, strength=0.45_R8P)
call sc%add_plane(floor_pl, palette='cividis', clim=[0.0_R8P, 2.4_R8P])
call sc%add_isosurface(q_iso, palette='vik', clim=[-0.8_R8P, 0.8_R8P], specular=0.35_R8P)
call sc%set_axes_box(.true., xlabel='x [m]', ylabel='y [m]', zlabel='z [m]')
call sc%set_triad(.true., corner='bottom-left', size_px=44.0_R8P)
call sc%set_scalebar(.true., length=2.0_R8P, unit='m', corner='bottom-right')
call sc%set_title('Taylor-Green Vortex: Q-Criterion & Floor Vorticity')
call sc%set_timestamp(time=1.5_R8P, unit='s', corner='top-right')
call sc%add_colorbar(palette='vik', clim=[-0.8_R8P, 0.8_R8P], label='Helicity', position='right')
call sc%save('cb_3d_annotated.png', iostat=ios, iomsg=msg)
!endregion annotate

if (ios /= 0_I4P) error stop msg
print '(A,I0)', 'cb_3d_annotated: triangles=', q_iso%n_triangles
endprogram cb_3d_annotated
