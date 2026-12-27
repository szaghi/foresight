program cb_optical_trio
! Side-by-side optical trio: shadowgraph, schlieren, and infinite-fringe interferogram of a 2D supersonic bow shock.
!run cb_optical_trio cb_optical_trio
use foresight, only : figure_object, interferogram_filter, schlieren_filter, shadowgraph_filter, I4P, R8P
implicit none
type(figure_object)           :: fig
integer(I4P), parameter       :: NX = 140_I4P, NY = 100_I4P
real(R8P)                     :: x(NX), y(NY), rho(NX, NY), grad(NX, NY), lap(NX, NY)
logical                       :: mask(NX, NY)
real(R8P), allocatable        :: sh(:,:), sc(:,:), inf(:,:)
real(R8P)                     :: hx, hy, xs_bow, dist, rx, ry, r2
integer(I4P)                  :: i, j

!region optical
hx = 3.0_R8P / real(NX, R8P)
hy = 2.4_R8P / real(NY, R8P)
do i = 1, NX
   x(i) = -0.8_R8P + (real(i, R8P) - 0.5_R8P) * hx
enddo
do j = 1, NY
   y(j) = -1.2_R8P + (real(j, R8P) - 0.5_R8P) * hy
enddo
! Synthetic blunt-body bow shock + expansion density field
do j = 1, NY
   xs_bow = -0.22_R8P + 0.55_R8P * y(j)**2
   do i = 1, NX
      dist = x(i) - xs_bow
      r2 = (x(i) - 0.55_R8P)**2 + y(j)**2
      mask(i, j) = r2 <= 0.35_R8P**2
      rho(i, j) = 1.4_R8P + 0.55_R8P * (0.5_R8P + 0.5_R8P * tanh(dist / 0.055_R8P)) * exp(-0.45_R8P * abs(y(j))) &
                  * (1.0_R8P + 0.35_R8P * exp(-r2 / 0.30_R8P))
   enddo
enddo
grad = 0.0_R8P ; lap = 0.0_R8P
do j = 2, NY - 1
   do i = 2, NX - 1
      rx = (rho(i + 1, j) - rho(i - 1, j)) / (2.0_R8P * hx)
      ry = (rho(i, j + 1) - rho(i, j - 1)) / (2.0_R8P * hy)
      grad(i, j) = hypot(rx, ry)
      lap(i, j) = (rho(i + 1, j) - 2.0_R8P * rho(i, j) + rho(i - 1, j)) / (hx * hx) + &
                  (rho(i, j + 1) - 2.0_R8P * rho(i, j) + rho(i, j - 1)) / (hy * hy)
   enddo
enddo

call shadowgraph_filter(lap, sh, tanh_map=.true., gain=1.6_R8P, blur_sigma=1.0_R8P, mask=mask)
call schlieren_filter(grad, sc, exp_map=.true., gain=6.0_R8P, clip_hi=99.7_R8P, mask=mask)
call interferogram_filter(rho, fringe=0.08_R8P, rho_ref=1.4_R8P, out=inf)

call fig%init(width=960_I4P, height=340_I4P)
call fig%set_multiplot(1_I4P, 3_I4P, title='Optical flow visualization presets (bow shock)')
call fig%set_title('Shadowgraph (tanh, blur=1)')
call fig%set_palette('gray') ; call fig%set_cbrange(0.0_R8P, 1.0_R8P) ; call fig%set_size(ratio=-1.0_R8P)
call fig%image(sh, x, y)
call fig%next_panel()
call fig%set_title('Schlieren (exp, gain=6)')
call fig%set_palette('magma') ; call fig%set_cbrange(0.0_R8P, 1.0_R8P) ; call fig%set_size(ratio=-1.0_R8P)
call fig%image(sc, x, y)
call fig%next_panel()
call fig%set_title('Interferogram (drho = 0.08)')
call fig%set_palette('gray') ; call fig%set_cbrange(0.0_R8P, 1.0_R8P) ; call fig%set_size(ratio=-1.0_R8P)
call fig%image(inf, x, y)
call fig%unset_multiplot()
call fig%save('cb_optical_trio.svg')
!endregion optical
endprogram cb_optical_trio
