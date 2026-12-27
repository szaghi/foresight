program cb_q_isosurface
!run cb_q_isosurface cb_q_isosurface
use foresight, only : isosurface_object, mesh_object, scene3d_object, I4P, R8P
implicit none
integer(I4P), parameter :: N = 48_I4P, G = 2_I4P
real(R8P),    parameter :: PI = acos(-1.0_R8P)
type(mesh_object)       :: mesh
type(isosurface_object) :: iso
type(scene3d_object)    :: sc
real(R8P), allocatable  :: u(:,:,:), v(:,:,:), w(:,:,:)
real(R8P)               :: lo(3), sp(3), x, y, z
integer(I4P)            :: i, j, k, ns, ios
character(len=:), allocatable :: msg

ns = N + 2_I4P * G
lo = [0.0_R8P, 0.0_R8P, 0.0_R8P]
sp = 2.0_R8P * PI / real(N, R8P)
allocate(u(ns, ns, ns), v(ns, ns, ns), w(ns, ns, ns))
do k = 1_I4P, ns
   z = lo(3) + (real(k - G, R8P) - 0.5_R8P) * sp(3)
   do j = 1_I4P, ns
      y = lo(2) + (real(j - G, R8P) - 0.5_R8P) * sp(2)
      do i = 1_I4P, ns
         x = lo(1) + (real(i - G, R8P) - 0.5_R8P) * sp(1)
         u(i, j, k) =  sin(x) * cos(y) * cos(z)
         v(i, j, k) = -cos(x) * sin(y) * cos(z)
         w(i, j, k) =  0.25_R8P * sin(z) * cos(x) * cos(y)
      enddo
   enddo
enddo
call mesh%init(1_I4P, ['u', 'v', 'w'])
call mesh%set_block(1_I4P, 'tg', lo, sp, [N, N, N], ghosts=reshape([G, G, G, G, G, G], [2, 3]), iostat=ios, iomsg=msg)
call mesh%set_field(1_I4P, 'u', u, ios, msg)
call mesh%set_field(1_I4P, 'v', v, ios, msg)
call mesh%set_field(1_I4P, 'w', w, ios, msg)

!region render
call iso%extract_mesh(mesh, 'q_criterion(u,v,w)', level=0.22_R8P, iostat=ios, iomsg=msg, &
                      color_expr='vorticity(u,v,w)', color_name='vorticity')
call sc%init(width=800_I4P, height=560_I4P, background='#ffffff', ssao=.true., ssaa=.true.)
call sc%set_camera([12.5_R8P, -9.5_R8P, 7.5_R8P], [PI, PI, PI], fov_deg=32.0_R8P)
call sc%add_isosurface(iso, palette='viridis', specular=0.35_R8P, shininess=36.0_R8P)
call sc%save('cb_q_isosurface.png', ios, msg)
!endregion render
if (ios /= 0_I4P) error stop msg
endprogram cb_q_isosurface
