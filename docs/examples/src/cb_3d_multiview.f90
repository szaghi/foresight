!< Cookbook example: 2x2 multi-view 3D CFD plate (Isometric, Top, Side, Front) with shared colorbar.
!run cb_3d_multiview cb_3d_multiview
program cb_3d_multiview
use foresight, only : I4P, R8P, isosurface_object, mesh_object, mesh_plane, scene3d_grid_object, scene3d_object, &
                      slice_field, surface_object
implicit none

integer(I4P), parameter       :: NX = 40_I4P, NY = 28_I4P, NZ = 28_I4P
integer(I4P)                  :: i, j, k, ios
real(R8P)                     :: x, y, z, dx, dy, dz, yc, zc, r2, rcore, pi
real(R8P), allocatable        :: q(:,:,:), u(:,:,:)
character(len=:), allocatable :: msg
type(mesh_object)             :: mesh
type(isosurface_object)       :: iso
type(mesh_plane)              :: sl
type(surface_object)          :: body
type(scene3d_object)          :: sc
type(scene3d_grid_object)     :: sg

pi = acos(-1.0_R8P)
dx = 3.5_R8P / real(NX, R8P) ; dy = 2.0_R8P / real(NY, R8P) ; dz = 2.0_R8P / real(NZ, R8P)
allocate(q(NX, NY, NZ), u(NX, NY, NZ))
do k = 1_I4P, NZ
   z = -1.0_R8P + (real(k, R8P) - 0.5_R8P) * dz
   do j = 1_I4P, NY
      y = -1.0_R8P + (real(j, R8P) - 0.5_R8P) * dy
      do i = 1_I4P, NX
         x = -0.5_R8P + (real(i, R8P) - 0.5_R8P) * dx
         yc = 0.28_R8P * sin(1.6_R8P * x)
         zc = 0.24_R8P * cos(1.6_R8P * x)
         rcore = 0.16_R8P + 0.04_R8P * max(0.0_R8P, x)
         r2 = ((y - yc)**2 + (z - zc)**2) / (rcore * rcore)
         q(i, j, k) = exp(-r2) + 0.85_R8P * exp(-((y + yc)**2 + (z + zc)**2) / (rcore * rcore))
         u(i, j, k) = 1.0_R8P - 0.55_R8P * exp(-0.8_R8P * r2) + 0.20_R8P * z
      enddo
   enddo
enddo

call mesh%init(1_I4P, ['Q', 'u'])
call mesh%set_block(1_I4P, 'wake', [-0.5_R8P, -1.0_R8P, -1.0_R8P], [dx, dy, dz], [NX, NY, NZ], iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
call mesh%set_field(1_I4P, 'Q', q, iostat=ios, iomsg=msg) ; if (ios /= 0_I4P) error stop msg
call mesh%set_field(1_I4P, 'u', u, iostat=ios, iomsg=msg) ; if (ios /= 0_I4P) error stop msg

call iso%extract_mesh(mesh, 'Q', level=0.45_R8P, iostat=ios, iomsg=msg, color_expr='u', color_name='u')
if (ios /= 0_I4P) error stop msg
call slice_field(mesh, 'u', sl, normal=3_I4P, position=-0.75_R8P, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
call make_sphere_stl(body, [-0.15_R8P, 0.0_R8P, 0.0_R8P], 0.26_R8P, 16_I4P, 24_I4P, ios, msg)
if (ios /= 0_I4P) error stop msg

!region multiview_3d
call sc%init(width=520_I4P, height=340_I4P, background='#0f172a', ssao=.true., ssaa=.true.)
call sc%add_surface(body, color='#cbd5e1', specular=0.45_R8P, shininess=48.0_R8P)
call sc%add_isosurface(iso, palette='plasma', clim=[0.4_R8P, 1.2_R8P], opacity=0.92_R8P)
call sc%add_plane(sl, palette='vik', clim=[0.4_R8P, 1.2_R8P])
call sc%set_triad(.true., corner='bottom-left', size_px=34.0_R8P)

call sg%init(2_I4P, 2_I4P, width=1160_I4P, height=740_I4P, background='#0f172a', &
             title='Multi-View 3D Vortex Wake (Isometric, Top, Side & Front)', gap_px=4_I4P)
call sg%add_shared_colorbar(palette='plasma', clim=[0.4_R8P, 1.2_R8P], label='u / U_inf', position='right')

call sc%set_camera([4.6_R8P, -3.4_R8P, 2.2_R8P], [1.1_R8P, 0.0_R8P, 0.0_R8P], fov_deg=28.0_R8P)
call sg%set_panel(1_I4P, 1_I4P, sc, label='(a) Isometric')

call sc%set_camera([1.1_R8P, 0.0_R8P, 5.4_R8P], [1.1_R8P, 0.0_R8P, 0.0_R8P], up=[0.0_R8P, 1.0_R8P, 0.0_R8P], fov_deg=28.0_R8P)
call sg%set_panel(1_I4P, 2_I4P, sc, label='(b) Top (XY)')

call sc%set_camera([1.1_R8P, -5.2_R8P, 0.0_R8P], [1.1_R8P, 0.0_R8P, 0.0_R8P], up=[0.0_R8P, 0.0_R8P, 1.0_R8P], fov_deg=28.0_R8P)
call sg%set_panel(2_I4P, 1_I4P, sc, label='(c) Side (XZ)')

call sc%set_camera([5.4_R8P, 0.0_R8P, 0.0_R8P], [1.1_R8P, 0.0_R8P, 0.0_R8P], up=[0.0_R8P, 0.0_R8P, 1.0_R8P], fov_deg=28.0_R8P)
call sg%set_panel(2_I4P, 2_I4P, sc, label='(d) Downstream (YZ)')

call sg%save('cb_3d_multiview.png', iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
call sg%save('cb_3d_multiview.html', iostat=ios, iomsg=msg)
!endregion multiview_3d
if (ios /= 0_I4P) error stop msg
call sc%free() ; call sg%free()

contains
   subroutine make_sphere_stl(surf, ctr, rad, nlat, nlon, iostat, iomsg)
   type(surface_object),          intent(out) :: surf
   real(R8P),                     intent(in)  :: ctr(3), rad
   integer(I4P),                  intent(in)  :: nlat, nlon
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   real(R8P), allocatable                     :: tv(:,:,:)
   real(R8P)                                  :: t0, t1, p0, p1, v00(3), v10(3), v01(3), v11(3)
   integer(I4P)                               :: il, ip, nt

   allocate(tv(3, 3, 2_I4P * nlat * nlon))
   nt = 0_I4P
   do il = 1_I4P, nlat
      t0 = pi * real(il - 1_I4P, R8P) / real(nlat, R8P)
      t1 = pi * real(il, R8P) / real(nlat, R8P)
      do ip = 1_I4P, nlon
         p0 = 2.0_R8P * pi * real(ip - 1_I4P, R8P) / real(nlon, R8P)
         p1 = 2.0_R8P * pi * real(ip, R8P) / real(nlon, R8P)
         v00 = ctr + rad * [sin(t0) * cos(p0), sin(t0) * sin(p0), cos(t0)]
         v10 = ctr + rad * [sin(t1) * cos(p0), sin(t1) * sin(p0), cos(t1)]
         v01 = ctr + rad * [sin(t0) * cos(p1), sin(t0) * sin(p1), cos(t0)]
         v11 = ctr + rad * [sin(t1) * cos(p1), sin(t1) * sin(p1), cos(t1)]
         nt = nt + 1_I4P ; tv(:, 1, nt) = v00 ; tv(:, 2, nt) = v10 ; tv(:, 3, nt) = v11
         nt = nt + 1_I4P ; tv(:, 1, nt) = v00 ; tv(:, 2, nt) = v11 ; tv(:, 3, nt) = v01
      enddo
   enddo
   call surf%set_triangles(tv(:, :, 1:nt), iostat, iomsg)
   endsubroutine make_sphere_stl
endprogram cb_3d_multiview
