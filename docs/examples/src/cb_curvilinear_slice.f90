program cb_curvilinear_slice
! Slice a smoothly warped 3D curvilinear block and overlay contours of its metric-transformed gradient.
!run cb_curvilinear_slice cb_curvilinear_slice
use foresight, only : figure_object, mesh_object, I4P, R8P
implicit none
type(mesh_object)             :: mesh
type(figure_object)           :: fig
integer(I4P), parameter       :: N = 24_I4P, NG = 2_I4P, NT = N + 2_I4P * NG
real(R8P), parameter          :: PI = acos(-1.0_R8P)
real(R8P)                     :: xyz(3, NT + 1, NT + 1, NT + 1), rho(NT, NT, NT)
real(R8P)                     :: xi, eta, zeta, x, y, z, p(3)
integer(I4P)                  :: i, j, k, g(2, 3), iostat
character(len=:), allocatable :: iomsg

!region curvilinear
do k = 1, NT + 1
   zeta = real(k - 1 - NG, R8P) / real(N, R8P)
   do j = 1, NT + 1
      eta = real(j - 1 - NG, R8P) / real(N, R8P)
      do i = 1, NT + 1
         xi = real(i - 1 - NG, R8P) / real(N, R8P)
         x = xi + 0.14_R8P * sin(PI * eta) * cos(0.5_R8P * PI * zeta)
         y = eta + 0.12_R8P * sin(PI * xi) * (1.0_R8P - 0.3_R8P * zeta)
         z = zeta + 0.08_R8P * sin(PI * xi) * sin(PI * eta)
         xyz(:, i, j, k) = [x, y, z]
      enddo
   enddo
enddo
g = NG
call mesh%init(1_I4P, ['rho'])
call mesh%set_curvilinear(1_I4P, 'warped', [N, N, N], xyz, ghosts=g, iostat=iostat, iomsg=iomsg)
do k = 1, NT
   do j = 1, NT
      do i = 1, NT
         p = mesh%blocks(1)%cell_center(i, j, k)
         rho(i, j, k) = 1.0_R8P + exp(-((p(1) - 0.55_R8P)**2 + (p(2) - 0.48_R8P)**2 + (p(3) - 0.5_R8P)**2) / 0.06_R8P)
      enddo
   enddo
enddo
call mesh%set_field(1_I4P, 'rho', rho, iostat, iomsg)

call fig%init(width=600_I4P, height=500_I4P)
call fig%set_title('Curvilinear block slice: grad(rho) at z = 0.5')
call fig%set_palette('magma')
call fig%set_cblabel('|grad(rho)|')
call fig%mesh_slice(mesh, 'grad(rho)', normal=3_I4P, position=0.5_R8P, points=180_I4P, &
                    levels=[0.8_R8P, 1.6_R8P, 2.4_R8P, 3.2_R8P], iostat=iostat, iomsg=iomsg)
if (iostat /= 0_I4P) error stop 'cb_curvilinear_slice: mesh_slice failed'
call fig%save('cb_curvilinear_slice.svg')
!endregion curvilinear
endprogram cb_curvilinear_slice
