program cb_q_criterion_slice
! Slice Q-criterion of a 3D Taylor-Green vortex with lambda2 = 0 vortex-core contours overlaid.
!run cb_q_criterion_slice cb_q_criterion_slice
use foresight, only : figure_object, mesh_object, I4P, R8P
implicit none
type(mesh_object)             :: mesh
type(figure_object)           :: fig
integer(I4P), parameter       :: N = 48_I4P, NG = 2_I4P, NT = N + 2_I4P * NG
real(R8P), parameter          :: PI = acos(-1.0_R8P), H = 2.0_R8P * PI / real(N, R8P)
real(R8P)                     :: u(NT, NT, NT), v(NT, NT, NT), w(NT, NT, NT), x, y, z
integer(I4P)                  :: i, j, k, g(2, 3), iostat
character(len=:), allocatable :: iomsg

!region qcriterion
g = NG
call mesh%init(1_I4P, ['u', 'v', 'w'])
call mesh%set_block(1_I4P, 'tg', [0.0_R8P, 0.0_R8P, 0.0_R8P], [H, H, H], [N, N, N], g, iostat=iostat, iomsg=iomsg)
do k = 1, NT
   z = mesh%blocks(1)%center(3_I4P, k)
   do j = 1, NT
      y = mesh%blocks(1)%center(2_I4P, j)
      do i = 1, NT
         x = mesh%blocks(1)%center(1_I4P, i)
         u(i, j, k) =  sin(x) * cos(y) * cos(z)
         v(i, j, k) = -cos(x) * sin(y) * cos(z)
         w(i, j, k) =  0.0_R8P
      enddo
   enddo
enddo
call mesh%set_field(1_I4P, 'u', u, iostat, iomsg)
call mesh%set_field(1_I4P, 'v', v, iostat, iomsg)
call mesh%set_field(1_I4P, 'w', w, iostat, iomsg)

call fig%init(width=600_I4P, height=520_I4P)
call fig%set_title('3D Taylor-Green vortex: Q-criterion at z = 0 (with Q = 0.2, 0.6 contours)')
call fig%set_palette('viridis')
call fig%set_cblabel('Q')
call fig%mesh_slice(mesh, 'q_criterion(u, v, w)', normal=3_I4P, position=0.1_R8P, &
                    levels=[0.0_R8P, 0.2_R8P, 0.6_R8P], contour_lc='white', iostat=iostat, iomsg=iomsg)
if (iostat /= 0_I4P) error stop 'cb_q_criterion_slice: mesh_slice failed'
call fig%save('cb_q_criterion_slice.svg')
!endregion qcriterion
endprogram cb_q_criterion_slice
