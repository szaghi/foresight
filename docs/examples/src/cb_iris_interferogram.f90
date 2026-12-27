program cb_iris_interferogram
! Inspired by IRIS fig-256 (Van Dyke fig. 256, Ashkenas & Bryson 1951): full-bleed infinite-fringe Mach-Zehnder
! interferogram of a detached bow wave standing ahead of a 10-degree semi-vertex wedge-plate at Mach 1.36.
!run cb_iris_interferogram cb_iris_interferogram
use foresight, only : figure_object, film_grain, interferogram_filter, plate_begin, plate_body_overlay, &
                      surface_object, I4P, I8P, R8P
implicit none
integer(I4P), parameter :: NX = 420_I4P, NY = 340_I4P
real(R8P),    parameter :: RHO_REF = 1.4_R8P
type(figure_object)     :: fig
type(surface_object)    :: wedge
real(R8P)               :: xs(NX), ys(NY), rho(NX, NY), poly(2, 5)
real(R8P), allocatable  :: inf(:,:)
real(R8P)               :: x, y, r, x_bow, d_bow, theta_sh, exp_fan, stag, drho
integer(I4P)            :: i, j, ios
character(len=:), allocatable :: msg

do i = 1_I4P, NX
   xs(i) = -1.1_R8P + (real(i, R8P) - 0.5_R8P) * 3.5_R8P / real(NX, R8P)
enddo
do j = 1_I4P, NY
   ys(j) = -1.45_R8P + (real(j, R8P) - 0.5_R8P) * 2.90_R8P / real(NY, R8P)
enddo

! 10-degree semi-vertex wedge-plate: apex at (0, 0), shoulder at x = 0.85, flat plate to x = 2.40
poly(:, 1) = [0.0_R8P,  0.0_R8P]
poly(:, 2) = [0.85_R8P, 0.15_R8P]
poly(:, 3) = [2.40_R8P, 0.15_R8P]
poly(:, 4) = [2.40_R8P, -0.15_R8P]
poly(:, 5) = [0.85_R8P, -0.15_R8P]
call wedge%set_loop(poly, ios, msg)

! Detached hyperbolic bow wave (standoff at x = -0.09) + stagnation compression + shoulder Prandtl-Meyer fan
do j = 1_I4P, NY
   y = ys(j) ; r = abs(y)
   x_bow = -0.09_R8P + 0.72_R8P * (sqrt(1.0_R8P + (r / 0.42_R8P)**2) - 1.0_R8P)
   do i = 1_I4P, NX
      x = xs(i)
      d_bow = x - x_bow
      if (d_bow <= -0.03_R8P) then
         rho(i, j) = RHO_REF
      else
         stag = 0.72_R8P * exp(-(hypot(x - 0.04_R8P, r) / 0.62_R8P)**1.35_R8P)
         theta_sh = atan2(max(r - 0.15_R8P, 1.0e-4_R8P), x - 0.85_R8P)
         exp_fan = 0.44_R8P * (0.5_R8P + 0.5_R8P * tanh((1.15_R8P - theta_sh) / 0.36_R8P)) * &
                   merge(1.0_R8P, 0.0_R8P, x > 0.72_R8P) * exp(-0.14_R8P * r)
         drho = (0.48_R8P + stag - exp_fan) * (0.5_R8P + 0.5_R8P * tanh(d_bow / 0.012_R8P))
         rho(i, j) = RHO_REF + max(drho, 0.035_R8P * (0.5_R8P + 0.5_R8P * tanh(d_bow / 0.012_R8P)))
      endif
   enddo
enddo

!region plate
call interferogram_filter(rho, fringe=0.068_R8P, rho_ref=RHO_REF, out=inf)
call film_grain(inf, amplitude=0.018_R8P, seed=256_I8P)

call plate_begin(fig, 820_I4P, 660_I4P, background='#ffffff')
call fig%set_palette('gray')
call fig%set_cbrange(0.0_R8P, 1.0_R8P)
call fig%image(inf, xs, ys)
call plate_body_overlay(fig, wedge, color='#1b1d20', mirror_y=.false.)
call fig%save('cb_iris_interferogram.png', iostat=ios, iomsg=msg)
!endregion plate
if (ios /= 0_I4P) error stop msg
endprogram cb_iris_interferogram
