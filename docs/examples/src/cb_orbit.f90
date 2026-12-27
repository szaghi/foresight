program cb_orbit
!run cb_orbit cb_orbit
use foresight, only : batch_manifest_object, encode_animation, isosurface_object, orbit_spec_object, render_orbit, &
                      scene3d_object, I4P, R8P
implicit none
integer(I4P), parameter :: N = 40_I4P
real(R8P),    parameter :: PI = acos(-1.0_R8P)
real(R8P)               :: q(N, N, N), hel(N, N, N), x, y, z, r2, th, dx
type(isosurface_object) :: iso
type(scene3d_object)    :: sc
type(orbit_spec_object) :: orb
type(batch_manifest_object) :: man
integer(I4P)            :: i, j, k, ios
character(len=:), allocatable :: msg

dx = 3.0_R8P / real(N - 1_I4P, R8P)
do k = 1_I4P, N
   z = -1.5_R8P + real(k - 1_I4P, R8P) * dx
   do j = 1_I4P, N
      y = -1.5_R8P + real(j - 1_I4P, R8P) * dx
      do i = 1_I4P, N
         x = -1.5_R8P + real(i - 1_I4P, R8P) * dx
         ! Twin counter-rotating helical vortex tubes (asymmetric 3D wake)
         th = atan2(y, x)
         r2 = (sqrt(x*x + y*y) - 0.72_R8P)**2 + (z - 0.25_R8P * sin(2.0_R8P * th))**2
         q(i, j, k) = exp(-r2 / 0.085_R8P) + 0.75_R8P * exp(-((x - 0.1_R8P)**2 + y**2 + (z / 1.4_R8P)**2) / 0.18_R8P)
         hel(i, j, k) = sin(2.0_R8P * th) * cos(z)
      enddo
   enddo
enddo

call iso%extract_grid(q, [-1.5_R8P, -1.5_R8P, -1.5_R8P], [dx, dx, dx], 0.42_R8P, color_field=hel)
if (iso%n_triangles < 10_I4P) error stop 'cb_orbit: empty isosurface'

call sc%init(width=360_I4P, height=270_I4P, background='#f6f7f9', ssao=.true.)
call sc%add_isosurface(iso, palette='vik', clim=[-0.9_R8P, 0.9_R8P], specular=0.35_R8P)
call orb%init(focal=[0.0_R8P, 0.0_R8P, 0.0_R8P], radius=4.6_R8P, elevation_deg=22.0_R8P, n_frames=24_I4P)
call render_orbit(sc, orb, 'cb_orbit_frames', 'frame', man, ios, msg)
if (ios /= 0_I4P) error stop msg
call encode_animation('cb_orbit_frames', 'frame', 'cb_orbit.gif', ios, msg, fps=12_I4P)
if (ios /= 0_I4P) error stop msg
call execute_command_line('rm -rf cb_orbit_frames')
endprogram cb_orbit
