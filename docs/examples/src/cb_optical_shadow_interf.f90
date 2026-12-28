!< Cookbook example: 2x2 shadowgraph & interferogram comparison plate showing photographic tanh shadowgraph,
!< signed log1p shadowgraph, infinite-fringe interferogram, and finite-fringe tilted-mirror interferogram.
!run cb_optical_shadow_interf cb_optical_shadow_interf
program cb_optical_shadow_interf
use foresight, only : I4P, R8P, figure_object, interferogram_filter, interferogram_finite, shadowgraph_filter

implicit none
integer(I4P), parameter :: NX = 240_I4P, NY = 160_I4P
real(R8P)               :: rho(NX, NY), lap(NX, NY), xax(NX), yax(NY)
logical                 :: mask(NX, NY)
real(R8P), allocatable  :: sh_tanh(:,:), sh_log(:,:), if_inf(:,:), if_fin(:,:)
real(R8P)               :: x, y, dx, dy, xshock, dist, r_cyl, wake
integer(I4P)            :: i, j, ios
character(len=:), allocatable :: msg
type(figure_object)     :: fig

dx = 4.0_R8P / real(NX, R8P)
dy = 2.6_R8P / real(NY, R8P)
do i = 1_I4P, NX
   xax(i) = -1.2_R8P + (real(i, R8P) - 0.5_R8P) * dx
enddo
do j = 1_I4P, NY
   yax(j) = -1.3_R8P + (real(j, R8P) - 0.5_R8P) * dy
enddo

do j = 1_I4P, NY
   y = yax(j)
   xshock = -0.58_R8P + 0.52_R8P * (sqrt(1.0_R8P + 3.2_R8P * y * y) - 1.0_R8P)
   do i = 1_I4P, NX
      x = xax(i)
      r_cyl = hypot(x, y)
      mask(i, j) = (r_cyl <= 0.35_R8P)
      dist = x - xshock
      wake = 0.0_R8P
      if (x > 0.25_R8P) then
         wake = 0.16_R8P * sin(11.0_R8P * x - 1.2_R8P * y) * exp(-((y / (0.36_R8P + 0.14_R8P * x))**2)) * &
                exp(-0.35_R8P * (x - 0.25_R8P))
      endif
      rho(i, j) = 1.0_R8P + 1.25_R8P * 0.5_R8P * (1.0_R8P + tanh(dist / 0.055_R8P)) * &
                  exp(-0.22_R8P * max(dist, 0.0_R8P)) - &
                  0.32_R8P * exp(-((r_cyl - 0.42_R8P) / 0.22_R8P)**2) * max(x, 0.0_R8P) + wake
   enddo
enddo

lap = 0.0_R8P
do j = 2_I4P, NY - 1_I4P
   do i = 2_I4P, NX - 1_I4P
      lap(i, j) = (rho(i + 1, j) - 2.0_R8P * rho(i, j) + rho(i - 1, j)) / (dx * dx) + &
                  (rho(i, j + 1) - 2.0_R8P * rho(i, j) + rho(i, j - 1)) / (dy * dy)
   enddo
enddo

!region shadow_interf
call shadowgraph_filter(lap, sh_tanh, tone='tanh',  gain=1.8_R8P, blur_sigma=0.8_R8P, mask=mask)
call shadowgraph_filter(lap, sh_log,  tone='log1p', gain=10.0_R8P, blur_sigma=0.6_R8P, mask=mask)
call interferogram_filter(rho, fringe=0.14_R8P, rho_ref=1.0_R8P, out=if_inf, contrast=0.95_R8P, mask=mask)
call interferogram_finite(rho, xax, yax, fringe=0.18_R8P, rho_ref=1.0_R8P, carrier_spacing=0.22_R8P, &
                          out=if_fin, carrier_angle=90.0_R8P, contrast=0.95_R8P, mask=mask)
!endregion shadow_interf

where (mask)
   sh_tanh = 0.12_R8P ; sh_log = 0.12_R8P ; if_inf = 0.12_R8P ; if_fin = 0.12_R8P
endwhere

call fig%init(width=1020_I4P, height=680_I4P)
call fig%set_multiplot(2_I4P, 2_I4P, title='Shadowgraph tone curves & infinite/finite-fringe interferograms')

call fig%set_title('Shadowgraph (tone = tanh, gain = 1.8)')
call fig%set_palette('gray') ; call fig%set_cbrange(0.0_R8P, 1.0_R8P) ; call fig%set_colorbox(.false.)
call fig%set_size(ratio=-1.0_R8P)
call fig%image(sh_tanh, xax, yax)

call fig%next_panel()
call fig%set_title('Shadowgraph (tone = log1p, gain = 10)')
call fig%set_palette('gray') ; call fig%set_cbrange(0.0_R8P, 1.0_R8P) ; call fig%set_colorbox(.false.)
call fig%set_size(ratio=-1.0_R8P)
call fig%image(sh_log, xax, yax)

call fig%next_panel()
call fig%set_title('Infinite-fringe interferogram (drho = 0.14)')
call fig%set_palette('gray') ; call fig%set_cbrange(0.0_R8P, 1.0_R8P) ; call fig%set_colorbox(.false.)
call fig%set_size(ratio=-1.0_R8P)
call fig%image(if_inf, xax, yax)

call fig%next_panel()
call fig%set_title('Finite-fringe Mach-Zehnder (carrier = 0.22, 90 deg)')
call fig%set_palette('gray') ; call fig%set_cbrange(0.0_R8P, 1.0_R8P) ; call fig%set_colorbox(.false.)
call fig%set_size(ratio=-1.0_R8P)
call fig%image(if_fin, xax, yax)

call fig%save('cb_optical_shadow_interf.png', iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
endprogram cb_optical_shadow_interf
