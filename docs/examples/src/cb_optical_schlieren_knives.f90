!< Cookbook example: 2x3 wind-tunnel schlieren knife-edge plate comparing vertical (0 deg), horizontal (90 deg),
!< oblique (45 deg), omnidirectional magnitude (inverted), Toepler dark-field, and Howes rainbow color schlieren.
!run cb_optical_schlieren_knives cb_optical_schlieren_knives
program cb_optical_schlieren_knives
use foresight, only : I4P, R8P, figure_object, schlieren_directional, schlieren_filter, schlieren_rainbow

implicit none
integer(I4P), parameter :: NX = 240_I4P, NY = 160_I4P
real(R8P)               :: rho(NX, NY), gx(NX, NY), gy(NX, NY), gmag(NX, NY), xax(NX), yax(NY)
logical                 :: mask(NX, NY)
real(R8P), allocatable  :: k0(:,:), k90(:,:), k45(:,:), kmag(:,:), kdf(:,:), rr(:,:), gg(:,:), bb(:,:)
real(R8P)               :: x, y, dx, dy, xshock, dist, r_cyl, wake
integer(I4P)            :: i, j, ios
character(len=:), allocatable :: msg
type(figure_object)     :: fig

! Synthetic supersonic bow shock + expansion fan + turbulent wake around a cylinder at (0, 0), R = 0.35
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
         wake = 0.22_R8P * sin(12.0_R8P * x - 1.4_R8P * y) * exp(-((y / (0.36_R8P + 0.14_R8P * x))**2)) * &
                exp(-0.35_R8P * (x - 0.25_R8P))
      endif
      rho(i, j) = 1.0_R8P + 1.35_R8P * 0.5_R8P * (1.0_R8P + tanh(dist / 0.055_R8P)) * &
                  exp(-0.22_R8P * max(dist, 0.0_R8P)) - &
                  0.38_R8P * exp(-((r_cyl - 0.42_R8P) / 0.22_R8P)**2) * max(x, 0.0_R8P) + wake
   enddo
enddo

gx = 0.0_R8P ; gy = 0.0_R8P ; gmag = 0.0_R8P
do j = 2_I4P, NY - 1_I4P
   do i = 2_I4P, NX - 1_I4P
      gx(i, j) = (rho(i + 1, j) - rho(i - 1, j)) / (2.0_R8P * dx)
      gy(i, j) = (rho(i, j + 1) - rho(i, j - 1)) / (2.0_R8P * dy)
      gmag(i, j) = hypot(gx(i, j), gy(i, j))
   enddo
enddo

!region knives
call schlieren_directional(gx, gy, k0,  knife_angle=0.0_R8P,  mode='knife', cutoff=0.5_R8P, gain=1.8_R8P, mask=mask)
call schlieren_directional(gx, gy, k90, knife_angle=90.0_R8P, mode='knife', cutoff=0.5_R8P, gain=1.8_R8P, mask=mask)
call schlieren_directional(gx, gy, k45, knife_angle=45.0_R8P, mode='knife', cutoff=0.5_R8P, gain=1.8_R8P, mask=mask)
call schlieren_filter(gmag, kmag, exp_map=.true., gain=5.5_R8P, invert=.true., mask=mask)
call schlieren_directional(gx, gy, kdf, mode='darkfield', cutoff=0.05_R8P, gain=6.0_R8P, mask=mask)
call schlieren_rainbow(gx, gy, rr, gg, bb, gain=4.5_R8P, mask=mask)
!endregion knives

! Mask interior body cleanly to dark gray / black
where (mask)
   k0 = 0.12_R8P ; k90 = 0.12_R8P ; k45 = 0.12_R8P ; kmag = 0.12_R8P ; kdf = 0.0_R8P
   rr = 0.18_R8P ; gg  = 0.18_R8P ; bb  = 0.20_R8P
endwhere

call fig%init(width=1140_I4P, height=620_I4P)
call fig%set_multiplot(2_I4P, 3_I4P, title='Wind-tunnel schlieren knife-edge modes (bow shock + wake)')

call fig%set_title('Vertical knife (0 deg, d rho / dx)')
call fig%set_palette('gray') ; call fig%set_cbrange(0.0_R8P, 1.0_R8P) ; call fig%set_colorbox(.false.)
call fig%set_size(ratio=-1.0_R8P)
call fig%image(k0, xax, yax)

call fig%next_panel()
call fig%set_title('Horizontal knife (90 deg, d rho / dy)')
call fig%set_palette('gray') ; call fig%set_cbrange(0.0_R8P, 1.0_R8P) ; call fig%set_colorbox(.false.)
call fig%set_size(ratio=-1.0_R8P)
call fig%image(k90, xax, yax)

call fig%next_panel()
call fig%set_title('Oblique knife (45 deg)')
call fig%set_palette('gray') ; call fig%set_cbrange(0.0_R8P, 1.0_R8P) ; call fig%set_colorbox(.false.)
call fig%set_size(ratio=-1.0_R8P)
call fig%image(k45, xax, yax)

call fig%next_panel()
call fig%set_title('Magnitude |grad rho| (inverted)')
call fig%set_palette('gray') ; call fig%set_cbrange(0.0_R8P, 1.0_R8P) ; call fig%set_colorbox(.false.)
call fig%set_size(ratio=-1.0_R8P)
call fig%image(kmag, xax, yax)

call fig%next_panel()
call fig%set_title('Toepler dark-field (cutoff = 0.05)')
call fig%set_palette('gray') ; call fig%set_cbrange(0.0_R8P, 1.0_R8P) ; call fig%set_colorbox(.false.)
call fig%set_size(ratio=-1.0_R8P)
call fig%image(kdf, xax, yax)

call fig%next_panel()
call fig%set_title('Rainbow schlieren (Howes HSV)')
call fig%set_size(ratio=-1.0_R8P)
call fig%rgbimage(255.0_R8P * rr, 255.0_R8P * gg, 255.0_R8P * bb, xax, yax)

call fig%save('cb_optical_schlieren_knives.png', iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
endprogram cb_optical_schlieren_knives
