!< Cookbook example: 3D CFD vortex & bluff-body scene with directional key-light shadow map and 3x3 PCF soft shadows.
!run cb_3d_shadows cb_3d_shadows
program cb_3d_shadows
use foresight, only : I4P, R8P, isosurface_object, mesh_object, mesh_plane, scene3d_object, slice_field, surface_object

implicit none
integer(I4P), parameter :: N = 48_I4P
real(R8P),    parameter :: PI = acos(-1.0_R8P)
real(R8P)               :: f_iso(N, N, N), col(N, N, N), flo(3), fsp(3), x, y, z, r1, r2
real(R8P), allocatable  :: box_v(:,:,:)
integer(I4P)            :: i, j, k, ios
character(len=:), allocatable :: msg
type(isosurface_object) :: iso
type(surface_object)    :: strut
type(mesh_object)       :: mesh
type(mesh_plane)        :: floor_pl
type(scene3d_object)    :: sc

flo = [-2.4_R8P, -2.4_R8P, 0.0_R8P]
fsp = [4.8_R8P / real(N - 1_I4P, R8P), 4.8_R8P / real(N - 1_I4P, R8P), 2.8_R8P / real(N - 1_I4P, R8P)]
do k = 1_I4P, N
   z = flo(3) + real(k - 1_I4P, R8P) * fsp(3)
   do j = 1_I4P, N
      y = flo(2) + real(j - 1_I4P, R8P) * fsp(2)
      do i = 1_I4P, N
         x = flo(1) + real(i - 1_I4P, R8P) * fsp(1)
         ! Twin lifted vortex arch hovering above z = 0 floor
         r1 = hypot(hypot(x, y) - 1.15_R8P, (z - 1.25_R8P) - 0.25_R8P * cos(2.0_R8P * atan2(y, x)))
         r2 = sqrt((x + 0.35_R8P)**2 + (y - 0.15_R8P)**2 + (z - 1.55_R8P)**2)
         f_iso(i, j, k) = max(0.30_R8P - r1, 0.42_R8P - r2)
         col(i, j, k) = 0.6_R8P * sin(1.2_R8P * x) * cos(1.2_R8P * y) + 0.3_R8P * z
      enddo
   enddo
enddo
call iso%extract_grid(f_iso, flo, fsp, 0.0_R8P, color_field=col, color_name='vorticity')

call make_box([-0.30_R8P, -0.30_R8P, 0.02_R8P], [0.30_R8P, 0.30_R8P, 1.35_R8P], box_v)
call strut%set_triangles(box_v, ios, msg)
if (ios /= 0_I4P) error stop msg

call mesh%init(1_I4P, ['p'])
call mesh%set_block(1_I4P, 'dom', flo, [4.8_R8P / real(N, R8P), 4.8_R8P / real(N, R8P), 2.8_R8P / real(N, R8P)], &
                    [N, N, N], iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
call mesh%set_field(1_I4P, 'p', col, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
call slice_field(mesh, 'p', floor_pl, normal=3_I4P, position=0.05_R8P, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg

!region shadows
call sc%init(width=960_I4P, height=640_I4P, background='#f5f6f8', ssao=.true., ssaa=.true.)
call sc%set_shadows(on=.true., size=1024_I4P, bias=0.004_R8P, strength=0.72_R8P)
call sc%set_camera([5.2_R8P, -5.0_R8P, 3.8_R8P], [0.0_R8P, 0.0_R8P, 0.75_R8P], fov_deg=32.0_R8P)
call sc%add_plane(floor_pl, palette='cividis', clim=[-1.2_R8P, 1.2_R8P], ambient=0.45_R8P, diffuse=0.55_R8P)
call sc%add_surface(strut, color='#525a66', specular=0.35_R8P)
call sc%add_isosurface(iso, palette='vik', clim=[-0.8_R8P, 1.2_R8P], specular=0.35_R8P)
call sc%save('cb_3d_shadows.png', iostat=ios, iomsg=msg)
!endregion shadows
if (ios /= 0_I4P) error stop msg

contains
   subroutine make_box(lo, hi, tv)
   real(R8P),              intent(in)  :: lo(3), hi(3)
   real(R8P), allocatable, intent(out) :: tv(:,:,:)
   real(R8P)                           :: c(3, 8)
   integer(I4P), parameter             :: f(3, 12) = reshape([ &
      1,2,3, 1,3,4, 5,7,6, 5,8,7, 1,5,6, 1,6,2, 4,3,7, 4,7,8, 1,4,8, 1,8,5, 2,6,7, 2,7,3], [3, 12])
   integer(I4P)                        :: t

   c(:, 1) = [lo(1), lo(2), lo(3)] ; c(:, 2) = [hi(1), lo(2), lo(3)]
   c(:, 3) = [hi(1), hi(2), lo(3)] ; c(:, 4) = [lo(1), hi(2), lo(3)]
   c(:, 5) = [lo(1), lo(2), hi(3)] ; c(:, 6) = [hi(1), lo(2), hi(3)]
   c(:, 7) = [hi(1), hi(2), hi(3)] ; c(:, 8) = [lo(1), hi(2), hi(3)]
   allocate(tv(3, 3, 12))
   do t = 1_I4P, 12_I4P
      tv(:, 1, t) = c(:, f(1, t)) ; tv(:, 2, t) = c(:, f(2, t)) ; tv(:, 3, t) = c(:, f(3, t))
   enddo
   endsubroutine make_box
endprogram cb_3d_shadows
