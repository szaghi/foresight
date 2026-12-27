program cb_streamtubes_3d
!run cb_streamtubes_3d cb_streamtubes_3d
use foresight, only : isosurface_object, scene3d_object, streamline3d_set, streamlines_to_tubes, &
                      trace_streamlines_3d, I4P, R8P
implicit none
integer(I4P), parameter :: N = 32_I4P, NS = 16_I4P
real(R8P),    parameter :: PI = acos(-1.0_R8P)
real(R8P)               :: u(N, N, N), v(N, N, N), w(N, N, N), seeds(3, NS)
real(R8P)               :: lo(3), sp(3), x, y, z, r, ang
type(streamline3d_set)  :: lines
type(isosurface_object) :: tubes
type(scene3d_object)    :: sc
integer(I4P)            :: i, j, k, s, ios
character(len=:), allocatable :: msg

lo = [-2.0_R8P, -2.0_R8P, 0.0_R8P]
sp = [4.0_R8P / real(N, R8P), 4.0_R8P / real(N, R8P), 5.0_R8P / real(N, R8P)]
do k = 1_I4P, N
   z = lo(3) + (real(k, R8P) - 0.5_R8P) * sp(3)
   do j = 1_I4P, N
      y = lo(2) + (real(j, R8P) - 0.5_R8P) * sp(2)
      do i = 1_I4P, N
         x = lo(1) + (real(i, R8P) - 0.5_R8P) * sp(1)
         r = hypot(x, y)
         u(i, j, k) = -y * exp(-0.18_R8P * r**2)
         v(i, j, k) =  x * exp(-0.18_R8P * r**2)
         w(i, j, k) =  0.55_R8P + 0.45_R8P * exp(-0.5_R8P * r**2)
      enddo
   enddo
enddo
do s = 1_I4P, NS
   ang = 2.0_R8P * PI * real(s - 1_I4P, R8P) / real(NS, R8P)
   r = 0.45_R8P + 0.55_R8P * real(mod(s, 2_I4P), R8P)
   seeds(:, s) = [r * cos(ang), r * sin(ang), 0.15_R8P]
enddo

!region render
call trace_streamlines_3d(u, v, w, lo, sp, seeds, lines, step=0.04_R8P, max_length=8.0_R8P)
call streamlines_to_tubes(lines, radius=0.045_R8P, tube_mesh=tubes, n_sides=12_I4P, scalar_name='speed')
call sc%init(width=800_I4P, height=560_I4P, background='#ffffff', ssao=.true., ssaa=.true.)
call sc%set_camera([5.5_R8P, -5.5_R8P, 4.2_R8P], [0.0_R8P, 0.0_R8P, 2.3_R8P], fov_deg=32.0_R8P)
call sc%add_isosurface(tubes, palette='magma', specular=0.35_R8P)
call sc%save('cb_streamtubes_3d.png', ios, msg)
!endregion render
if (ios /= 0_I4P) error stop msg
endprogram cb_streamtubes_3d
