program cb_png_plate
! Render a 2D CFD schlieren + Mach contour plate directly to standalone PNG (zero external libraries).
!run cb_png_plate cb_png_plate
use foresight, only : figure_object, schlieren_filter, I4P, R8P
implicit none
type(figure_object)           :: fig
integer(I4P), parameter       :: NX = 160_I4P, NY = 110_I4P
real(R8P)                     :: x(NX), y(NY), rho(NX, NY), grad(NX, NY)
logical                       :: mask(NX, NY)
real(R8P), allocatable        :: sc(:,:)
real(R8P)                     :: hx, hy, xs_bow, dist, rx, ry, r2
integer(I4P)                  :: i, j, iostat
character(len=:), allocatable :: iomsg

!region pngplate
hx = 3.0_R8P / real(NX, R8P)
hy = 2.2_R8P / real(NY, R8P)
do i = 1, NX ; x(i) = -0.8_R8P + (real(i, R8P) - 0.5_R8P) * hx ; enddo
do j = 1, NY ; y(j) = -1.1_R8P + (real(j, R8P) - 0.5_R8P) * hy ; enddo
do j = 1, NY
   xs_bow = -0.22_R8P + 0.55_R8P * y(j)**2
   do i = 1, NX
      dist = x(i) - xs_bow
      r2 = (x(i) - 0.55_R8P)**2 + y(j)**2
      mask(i, j) = r2 <= 0.34_R8P**2
      rho(i, j) = 1.4_R8P + 0.55_R8P * (0.5_R8P + 0.5_R8P * tanh(dist / 0.055_R8P)) * exp(-0.45_R8P * abs(y(j)))
   enddo
enddo
grad = 0.0_R8P
do j = 2, NY - 1
   do i = 2, NX - 1
      rx = (rho(i + 1, j) - rho(i - 1, j)) / (2.0_R8P * hx)
      ry = (rho(i, j + 1) - rho(i, j - 1)) / (2.0_R8P * hy)
      grad(i, j) = hypot(rx, ry)
   enddo
enddo
call schlieren_filter(grad, sc, exp_map=.true., gain=6.0_R8P, clip_hi=99.7_R8P, mask=mask)

call fig%init(width=640_I4P, height=440_I4P)
call fig%set_theme('night')
call fig%set_title('Standalone PNG: Schlieren $|\nabla\rho|$ (magma)')
call fig%set_xlabel('$x / D$')
call fig%set_ylabel('$y / D$')
call fig%set_palette('magma')
call fig%set_cbrange(0.0_R8P, 1.0_R8P)
call fig%set_size(ratio=-1.0_R8P)
call fig%image(sc, x, y)
call fig%save('cb_png_plate.png', iostat=iostat, iomsg=iomsg)
if (iostat /= 0_I4P) error stop 'cb_png_plate: save png failed'
!endregion pngplate
endprogram cb_png_plate
