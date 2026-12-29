!< Cookbook example: nested translucent 3D CFD isosurfaces and semi-transparent slice over an opaque core body.
!run cb_3d_translucent cb_3d_translucent
program cb_3d_translucent
use foresight, only : I4P, R8P, isosurface_object, mesh_object, mesh_plane, scene3d_object, slice_field

implicit none
integer(I4P), parameter :: N = 48_I4P
real(R8P),    parameter :: PI = acos(-1.0_R8P)
real(R8P)               :: f_core(N, N, N), f_shell(N, N, N), f_outer(N, N, N), col(N, N, N)
real(R8P)               :: lo(3), sp(3), x, y, z, r, ang
integer(I4P)            :: i, j, k, ios
character(len=:), allocatable :: msg
type(isosurface_object) :: iso_core, iso_mid, iso_outer
type(mesh_object)       :: mesh
type(mesh_plane)        :: pl
type(scene3d_object)    :: sc

lo = [-2.0_R8P, -2.0_R8P, -2.0_R8P]
sp = 4.0_R8P / real(N - 1_I4P, R8P)
do k = 1_I4P, N
   z = lo(3) + real(k - 1_I4P, R8P) * sp(3)
   do j = 1_I4P, N
      y = lo(2) + real(j - 1_I4P, R8P) * sp(2)
      do i = 1_I4P, N
         x = lo(1) + real(i - 1_I4P, R8P) * sp(1)
         r = sqrt(x * x + y * y + z * z)
         ang = atan2(y, x)
         f_core(i, j, k)  = 0.58_R8P - r
         f_shell(i, j, k) = 1.08_R8P + 0.14_R8P * sin(3.0_R8P * ang) * cos(2.0_R8P * z) - r
         f_outer(i, j, k) = 1.62_R8P + 0.10_R8P * cos(2.0_R8P * x) * cos(2.0_R8P * y) - r
         col(i, j, k)     = z + 0.35_R8P * sin(2.0_R8P * x)
      enddo
   enddo
enddo

call iso_core%extract_grid(f_core, lo, sp, 0.0_R8P)
call iso_mid%extract_grid(f_shell, lo, sp, 0.0_R8P, color_field=col, color_name='helicity')
call iso_outer%extract_grid(f_outer, lo, sp, 0.0_R8P)

call mesh%init(1_I4P, ['q'])
call mesh%set_block(1_I4P, 'dom', lo, [4.0_R8P / real(N, R8P), 4.0_R8P / real(N, R8P), 4.0_R8P / real(N, R8P)], [N, N, N], &
                    iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
call mesh%set_field(1_I4P, 'q', col, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
call slice_field(mesh, 'q', pl, normal=3_I4P, position=-1.45_R8P, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg

!region translucent
call sc%init(width=960_I4P, height=640_I4P, background='#f8f9fb', ssao=.true., ssaa=.true.)
call sc%set_camera([4.6_R8P, -4.4_R8P, 2.8_R8P], [0.0_R8P, 0.0_R8P, -0.1_R8P], fov_deg=32.0_R8P)
call sc%add_plane(pl, palette='magma', clim=[-2.0_R8P, 2.0_R8P], opacity=0.85_R8P)
call sc%add_isosurface(iso_core,  color='#3a404a', specular=0.45_R8P, opacity=1.0_R8P)
call sc%add_isosurface(iso_mid,   palette='vik', clim=[-1.5_R8P, 1.5_R8P], specular=0.35_R8P, opacity=0.48_R8P)
call sc%add_isosurface(iso_outer, color='#2c8ec8', specular=0.50_R8P, opacity=0.22_R8P)
call sc%save('cb_3d_translucent.png', iostat=ios, iomsg=msg)
!endregion translucent
if (ios /= 0_I4P) error stop msg
endprogram cb_3d_translucent
