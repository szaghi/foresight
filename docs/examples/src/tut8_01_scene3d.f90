!< Tutorial 8.1: complete minimal 3D CFD scene — Q-isosurface with edges, clip plane, glyphs, and HUD.
!run tut8_01_scene3d tut8_01_scene3d
program tut8_01_scene3d
use foresight, only : I4P, R8P, isosurface_object, mesh_object, mesh_sample_glyphs, &
                      scene3d_object, write_vtk
implicit none

integer(I4P), parameter       :: N = 28_I4P
real(R8P),    parameter       :: PI = acos(-1.0_R8P), L = 2.0_R8P * PI
real(R8P), allocatable        :: u(:,:,:), v(:,:,:), w(:,:,:), r(:,:,:), pts(:,:), vecs(:,:), spd(:)
real(R8P)                     :: dx, x, y, z
integer(I4P)                  :: i, j, k, ios
character(len=:), allocatable :: msg
type(mesh_object)             :: mesh
type(isosurface_object)       :: q_iso
type(scene3d_object)          :: sc

! 1. Build a 3D Taylor-Green vortex mesh and save tut8_tgv.vti for downstream chapters & scripts
dx = L / real(N, R8P)
allocate(u(N, N, N), v(N, N, N), w(N, N, N), r(N, N, N))
do k = 1_I4P, N
   z = (real(k, R8P) - 0.5_R8P) * dx
   do j = 1_I4P, N
      y = (real(j, R8P) - 0.5_R8P) * dx
      do i = 1_I4P, N
         x = (real(i, R8P) - 0.5_R8P) * dx
         u(i, j, k) =  sin(x) * cos(y) * cos(z)
         v(i, j, k) = -cos(x) * sin(y) * cos(z)
         w(i, j, k) =  0.25_R8P * sin(2.0_R8P * z) * sin(x) * sin(y)
         r(i, j, k) =  1.0_R8P + 0.5_R8P * exp(-((x - PI)**2 + (y - PI)**2 + (z - PI)**2) / 2.2_R8P)
      enddo
   enddo
enddo

call mesh%init(1_I4P, ['u', 'v', 'w', 'r'])
call mesh%set_block(1_I4P, 'tgv', [0.0_R8P, 0.0_R8P, 0.0_R8P], [dx, dx, dx], [N, N, N], iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
call mesh%set_field(1_I4P, 'u', u, iostat=ios, iomsg=msg) ; if (ios /= 0_I4P) error stop msg
call mesh%set_field(1_I4P, 'v', v, iostat=ios, iomsg=msg) ; if (ios /= 0_I4P) error stop msg
call mesh%set_field(1_I4P, 'w', w, iostat=ios, iomsg=msg) ; if (ios /= 0_I4P) error stop msg
call mesh%set_field(1_I4P, 'r', r, iostat=ios, iomsg=msg) ; if (ios /= 0_I4P) error stop msg
call write_vtk('tut8_tgv.vti', mesh, ios, msg)
if (ios /= 0_I4P) error stop msg

! 2. Extract Q-criterion isosurface colored by speed, plus strided 3D velocity arrow glyphs
call q_iso%extract_mesh(mesh, 'q_criterion(u,v,w)', level=0.22_R8P, iostat=ios, iomsg=msg, &
                        color_expr='sqrt(u**2+v**2+w**2)', color_name='speed')
if (ios /= 0_I4P) error stop msg
call mesh_sample_glyphs(mesh, 'u', 'v', 'w', stride=6_I4P, pts=pts, vecs=vecs, iostat=ios, iomsg=msg, scalars=spd)
if (ios /= 0_I4P) error stop msg

! 3. Configure headless 3D scene: camera, SSAO, clip plane, surface-with-edges, glyphs, and native HUD
call sc%init(width=900_I4P, height=580_I4P, background='#0f172a', ssao=.true., ssaa=.true.)
call sc%set_camera([12.8_R8P, -11.0_R8P, 8.2_R8P], [PI, PI, PI], up=[0.0_R8P, 0.0_R8P, 1.0_R8P], fov_deg=34.0_R8P)
call sc%set_clip_plane(origin=[PI, PI, PI], normal=[-1.0_R8P, 0.3_R8P, 0.0_R8P])
call sc%add_isosurface(q_iso, palette='plasma', clim=[0.0_R8P, 1.0_R8P], specular=0.35_R8P, &
                       edges=.true., edge_color='#0b1220', edge_width=0.8_R8P)
call sc%add_glyphs(pts, vecs, kind='arrow', scale=0.6_R8P, scalars=spd, palette='plasma', clim=[0.0_R8P, 1.0_R8P])
call sc%set_title('Taylor-Green Q-Isosurface, Edges & 3D Glyphs')
call sc%add_colorbar(palette='plasma', clim=[0.0_R8P, 1.0_R8P], label='|u|', position='right')
call sc%set_triad(.true., corner='bottom-left', size_px=42.0_R8P)

call sc%save('tut8_01_iso.png', iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
endprogram tut8_01_scene3d
