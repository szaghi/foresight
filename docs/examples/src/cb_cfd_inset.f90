program cb_cfd_inset
!run cb_cfd_inset cb_cfd_inset
use foresight, only : figure_object, plate_begin, plate_body_overlay, plate_inset, plate_scalar_rgb, &
                      schlieren_filter, surface_object, I4P, R8P
implicit none
integer(I4P), parameter :: NX = 300_I4P, NY = 170_I4P
type(figure_object)     :: fig
type(surface_object)    :: body
real(R8P)               :: ext(4), zoom(4), ibox(4), xs(NX), ys(NY), grad(NX, NY), poly(2, 4)
real(R8P)               :: sx(40), sy(40), x, y, xw, d
real(R8P), allocatable  :: sch(:,:), r(:,:), g(:,:), b(:,:)
integer(I4P)            :: i, j, ios
character(len=:), allocatable :: msg

ext  = [-3.0_R8P, 15.0_R8P, 0.0_R8P, 10.0_R8P]
zoom = [-0.8_R8P,  2.2_R8P, 0.0_R8P,  1.8_R8P]
ibox = [0.60_R8P, 0.46_R8P, 0.36_R8P, 0.46_R8P]
do i = 1_I4P, NX
   xs(i) = ext(1) + (real(i, R8P) - 0.5_R8P) * (ext(2) - ext(1)) / real(NX, R8P)
enddo
do j = 1_I4P, NY
   ys(j) = ext(3) + (real(j, R8P) - 0.5_R8P) * (ext(4) - ext(3)) / real(NY, R8P)
enddo

poly(:, 1) = [0.0_R8P, 0.0_R8P]
poly(:, 2) = [15.0_R8P, 0.0_R8P]
poly(:, 3) = [15.0_R8P, 1.0_R8P]
poly(:, 4) = [2.75_R8P, 1.0_R8P]
call body%set_loop(poly, ios, msg)

do j = 1_I4P, NY
   y = ys(j)
   xw = -0.35_R8P + 0.14_R8P * y**1.72_R8P
   do i = 1_I4P, NX
      x = xs(i)
      d = (x - xw) / 0.18_R8P
      grad(i, j) = 1.0_R8P / (cosh(d)**2) + &
                   0.38_R8P * exp(-((x - (2.75_R8P + 1.1_R8P * max(y - 1.0_R8P, 0.0_R8P))) / 0.35_R8P)**2) * &
                   0.5_R8P * (1.0_R8P + tanh((y - 1.0_R8P) / 0.12_R8P))
   enddo
enddo
call schlieren_filter(grad, sch, exp_map=.true., gain=6.0_R8P)
call plate_scalar_rgb(sch, 'magma', r, g, b, vmin=0.0_R8P, vmax=1.0_R8P)
do i = 1_I4P, 40_I4P
   sy(i) = 0.0_R8P + 2.6_R8P * real(i - 1_I4P, R8P) / 39.0_R8P
   sx(i) = 2.75_R8P - 2.3_R8P * sqrt(max(1.0_R8P - (sy(i) / 2.6_R8P)**2, 0.0_R8P))
enddo

!region inset
call plate_begin(fig, 900_I4P, 500_I4P, background='#000000', multiplot=.true.)
call fig%rgbimage(r, g, b, xs, ys)
call fig%plot(sx, sy, with='lines', lc='#7fb3e6', lw=1.2_R8P, dt=2_I4P)
call plate_body_overlay(fig, body, color='#d9d4c7')
call fig%set_xrange(ext(1), ext(2))
call fig%set_yrange(ext(3), ext(4))
call fig%set_label('detached bow wave', -2.4_R8P, 5.8_R8P, color='#f3efe4', front=.true.)
call fig%set_arrow(0.8_R8P, 5.5_R8P, 1.6_R8P, 4.4_R8P, lc='#f3efe4', lw=0.9_R8P, front=.true.)
call fig%set_label('expansion fan at shoulder', 4.6_R8P, 2.8_R8P, color='#f3efe4', front=.true.)
call fig%set_arrow(4.5_R8P, 2.6_R8P, 3.1_R8P, 1.4_R8P, lc='#f3efe4', lw=0.9_R8P, front=.true.)

call plate_inset(fig, ext, ibox, zoom, border_lc='#f3efe4', border_lw=1.2_R8P)
call fig%rgbimage(r, g, b, xs, ys)
call fig%plot(sx, sy, with='lines', lc='#7fb3e6', lw=1.2_R8P, dt=2_I4P)
call plate_body_overlay(fig, body, color='#d9d4c7')
call fig%set_label('apex standoff, dashed: M = 1', 0.35_R8P, 1.35_R8P, color='#f3efe4', front=.true.)
call fig%save('cb_cfd_inset.png')
!endregion inset
endprogram cb_cfd_inset
