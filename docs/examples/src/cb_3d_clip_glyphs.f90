!< Cookbook example: 3D clip plane, surface-with-edges wireframe overlay, 3D vector arrow glyphs, and native HUD.
!run cb_3d_clip_glyphs cb_3d_clip_glyphs
program cb_3d_clip_glyphs
use foresight, only : I4P, R8P, isosurface_object, mesh_object, mesh_plane, mesh_sample_glyphs, &
                      scene3d_object, slice_field
implicit none

integer(I4P), parameter :: NX = 32_I4P, NY = 32_I4P, NZ = 32_I4P
real(R8P),    parameter :: PI = acos(-1.0_R8P), L = 2.0_R8P * PI
type(mesh_object)       :: mesh
type(isosurface_object) :: q_iso
type(mesh_plane)        :: floor_pl
type(scene3d_object)    :: sc
real(R8P), allocatable  :: u(:,:,:), v(:,:,:), w(:,:,:), pts(:,:), vecs(:,:), spd(:)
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
         w(i, j, k) =  0.25_R8P * sin(2.0_R8P * z) * sin(x) * sin(y)
      enddo
   enddo
enddo
call mesh%set_field(1_I4P, 'u', u, iostat=ios, iomsg=msg) ; if (ios /= 0_I4P) error stop msg
call mesh%set_field(1_I4P, 'v', v, iostat=ios, iomsg=msg) ; if (ios /= 0_I4P) error stop msg
call mesh%set_field(1_I4P, 'w', w, iostat=ios, iomsg=msg) ; if (ios /= 0_I4P) error stop msg

call q_iso%extract_mesh(mesh, 'q_criterion(u,v,w)', level=0.22_R8P, iostat=ios, iomsg=msg, &
                        color_expr='sqrt(u**2+v**2+w**2)', color_name='speed')
if (ios /= 0_I4P) error stop msg
call slice_field(mesh, 'vorticity(u,v,w)', floor_pl, normal=3_I4P, position=0.12_R8P, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
call mesh_sample_glyphs(mesh, 'u', 'v', 'w', stride=6_I4P, pts=pts, vecs=vecs, iostat=ios, iomsg=msg, scalars=spd)
if (ios /= 0_I4P) error stop msg

!region clip_glyphs
call sc%init(width=960_I4P, height=640_I4P, background='#0d131a', ssao=.true., ssaa=.true.)
call sc%set_camera([13.2_R8P, -11.4_R8P, 8.6_R8P], [PI, PI, PI], fov_deg=34.0_R8P)
call sc%set_clip_plane(origin=[PI, PI, PI], normal=[-1.0_R8P, 0.35_R8P, 0.0_R8P])
call sc%add_plane(floor_pl, palette='cividis', clim=[0.0_R8P, 2.2_R8P])
call sc%add_isosurface(q_iso, palette='plasma', clim=[0.0_R8P, 1.1_R8P], specular=0.35_R8P, &
                       edges=.true., edge_color='#0f172a', edge_width=0.85_R8P)
call sc%add_glyphs(pts, vecs, kind='arrow', scale=0.65_R8P, scalars=spd, palette='plasma', clim=[0.0_R8P, 1.1_R8P])
call sc%set_title('Clipped Q-Isosurface with Edges & 3D Velocity Glyphs')
call sc%add_colorbar(palette='plasma', clim=[0.0_R8P, 1.1_R8P], label='|u|', position='right')
call sc%set_triad(.true., corner='bottom-left', size_px=44.0_R8P)
call sc%save('cb_3d_clip_glyphs.png', iostat=ios, iomsg=msg)
!endregion clip_glyphs

if (ios /= 0_I4P) error stop msg
print '(A,I0)', 'cb_3d_clip_glyphs: glyphs=', size(pts, 2)
endprogram cb_3d_clip_glyphs
