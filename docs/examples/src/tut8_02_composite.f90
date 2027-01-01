!< Tutorial 8.2: composite 3D scene — opaque body, floor & oblique slices, translucent iso, shadows, and HUD.
!run tut8_02_composite tut8_02_composite
program tut8_02_composite
use foresight, only : I4P, R8P, isosurface_object, mesh_object, mesh_oblique_plane, mesh_plane, &
                      read_vtk, scene3d_object, slice_field, slice_oblique_field, surface_object
implicit none

real(R8P), parameter          :: PI = acos(-1.0_R8P)
type(mesh_object)             :: mesh
type(isosurface_object)       :: q_iso
type(mesh_plane)              :: floor_pl
type(mesh_oblique_plane)      :: obl_pl
type(surface_object)          :: sphere
type(scene3d_object)          :: sc
integer(I4P)                  :: ios
character(len=:), allocatable :: msg

call read_vtk('tut8_tgv.vti', mesh, ios, msg) ; if (ios /= 0_I4P) error stop msg
call q_iso%extract_mesh(mesh, 'q_criterion(u,v,w)', level=0.25_R8P, iostat=ios, iomsg=msg, &
                        color_expr='vorticity(u,v,w)', color_name='vort')
if (ios /= 0_I4P) error stop msg
call slice_field(mesh, 'vorticity(u,v,w)', floor_pl, normal=3_I4P, position=0.15_R8P, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
call slice_oblique_field(mesh, 'r', [PI, PI, PI], [0.7_R8P, 0.7_R8P, 0.1_R8P], obl_pl, ios, msg)
if (ios /= 0_I4P) error stop msg
call make_sphere(sphere, [PI, PI, PI], 0.85_R8P, 16_I4P, 24_I4P, ios, msg)
if (ios /= 0_I4P) error stop msg

call sc%init(width=920_I4P, height=600_I4P, background='#f8fafc', ssao=.true., ssaa=.true.)
call sc%set_camera([13.5_R8P, -10.5_R8P, 8.5_R8P], [PI, PI, PI], fov_deg=32.0_R8P)
call sc%set_shadows(.true., size=1024_I4P, bias=0.004_R8P, strength=0.60_R8P)

! Layer opaque sphere + floor slice + translucent oblique slice + translucent Q-isosurface
call sc%add_surface(sphere, color='#64748b', specular=0.45_R8P, shininess=48.0_R8P)
call sc%add_plane(floor_pl, palette='cividis', clim=[0.0_R8P, 2.2_R8P])
call sc%add_oblique(obl_pl, palette='vik', clim=[1.0_R8P, 1.5_R8P], opacity=0.42_R8P)
call sc%add_isosurface(q_iso, palette='plasma', clim=[0.5_R8P, 2.0_R8P], opacity=0.62_R8P)

! Native 3D HUD: title, timestamp, bounding-box axes, triad, scale bar, and colorbar
call sc%set_title('Composite 3D Scene: Body + Slices + Translucent Q + Shadows')
call sc%set_timestamp(time=3.50_R8P, unit='s')
call sc%set_axes_box(.true., xlabel='x', ylabel='y', zlabel='z')
call sc%set_triad(.true., corner='bottom-left', size_px=42.0_R8P)
call sc%set_scalebar(.true., length=2.0_R8P, unit='m', corner='bottom-right')
call sc%add_colorbar(palette='plasma', clim=[0.5_R8P, 2.0_R8P], label='|omega|', position='right')

call sc%save('tut8_02_composite.png', iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg

contains
   subroutine make_sphere(surf, ctr, rad, nlat, nlon, iostat, iomsg)
   type(surface_object),          intent(out) :: surf
   real(R8P),                     intent(in)  :: ctr(3), rad
   integer(I4P),                  intent(in)  :: nlat, nlon
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   real(R8P), allocatable                     :: tv(:,:,:)
   real(R8P)                                  :: t0, t1, p0, p1, v00(3), v10(3), v01(3), v11(3)
   integer(I4P)                               :: il, ip, nt

   allocate(tv(3, 3, 2_I4P * nlat * nlon)) ; nt = 0_I4P
   do il = 1_I4P, nlat
      t0 = PI * real(il - 1_I4P, R8P) / real(nlat, R8P) ; t1 = PI * real(il, R8P) / real(nlat, R8P)
      do ip = 1_I4P, nlon
         p0 = 2.0_R8P * PI * real(ip - 1_I4P, R8P) / real(nlon, R8P)
         p1 = 2.0_R8P * PI * real(ip, R8P) / real(nlon, R8P)
         v00 = ctr + rad * [sin(t0) * cos(p0), sin(t0) * sin(p0), cos(t0)]
         v10 = ctr + rad * [sin(t1) * cos(p0), sin(t1) * sin(p0), cos(t1)]
         v01 = ctr + rad * [sin(t0) * cos(p1), sin(t0) * sin(p1), cos(t0)]
         v11 = ctr + rad * [sin(t1) * cos(p1), sin(t1) * sin(p1), cos(t1)]
         nt = nt + 1_I4P ; tv(:, 1, nt) = v00 ; tv(:, 2, nt) = v10 ; tv(:, 3, nt) = v11
         nt = nt + 1_I4P ; tv(:, 1, nt) = v00 ; tv(:, 2, nt) = v11 ; tv(:, 3, nt) = v01
      enddo
   enddo
   call surf%set_triangles(tv(:, :, 1:nt), iostat, iomsg)
   endsubroutine make_sphere
endprogram tut8_02_composite
