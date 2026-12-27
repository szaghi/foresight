program cb_iris_schlieren_plate
! Inspired by IRIS fig-259 (cone-cylinder at Mach 1.84): photographic horizontal-knife-edge schlieren with film grain
! & vignette (top) paired with grayscale schlieren + clustered inflow & Jobard-Lefer wake streamlines (bottom).
!run cb_iris_schlieren_plate cb_iris_schlieren_plate
use foresight, only : figure_object, film_grain, plate_begin, plate_body_overlay, seed_inflow_rake, streamline_set, &
                      surface_object, trace_streamlines, trace_streamlines_even, vignette, I4P, I8P, R8P
implicit none
integer(I4P), parameter :: NX = 380_I4P, NY = 180_I4P, NY_H = 120_I4P
real(R8P),    parameter :: PI = acos(-1.0_R8P), BETA = 35.1_R8P * PI / 180.0_R8P
type(figure_object)     :: fig
type(surface_object)    :: body_full, body_half
type(streamline_set)    :: sl_in, sl_wake
real(R8P)               :: xs(NX), ys(NY), yh(NY_H), ext(4), poly_f(2, 5), poly_h(2, 4)
real(R8P)               :: sch_photo(NX, NY), sch_str(NX, NY_H), u(NX, NY_H), v(NX, NY_H)
real(R8P), allocatable  :: seeds(:,:)
logical                 :: solid(NX, NY_H), wake(NX, NY_H)
real(R8P)               :: x, y, r, r_sh, r_exp, r_neck, s_sgn, d_sh, d_exp, d_base, w_turb, xr, yr
integer(I4P)            :: i, j, ios
character(len=:), allocatable :: msg

do i = 1_I4P, NX
   xs(i) = -0.3_R8P + (real(i, R8P) - 0.5_R8P) * 6.5_R8P / real(NX, R8P)
enddo
do j = 1_I4P, NY
   ys(j) = -1.65_R8P + (real(j, R8P) - 0.5_R8P) * 3.30_R8P / real(NY, R8P)
enddo
do j = 1_I4P, NY_H
   yh(j) = (real(j, R8P) - 0.5_R8P) * 1.95_R8P / real(NY_H, R8P)
enddo
ext = [-0.3_R8P, 6.2_R8P, 0.0_R8P, 1.95_R8P]

! Cone-cylinder body: nose at (0,0), shoulder at (1.9, 0.45), base at x = 4.6
poly_f(:, 1) = [0.0_R8P,  0.0_R8P]
poly_f(:, 2) = [1.9_R8P,  0.45_R8P]
poly_f(:, 3) = [4.6_R8P,  0.45_R8P]
poly_f(:, 4) = [4.6_R8P, -0.45_R8P]
poly_f(:, 5) = [1.9_R8P, -0.45_R8P]
call body_full%set_loop(poly_f, ios, msg)
poly_h(:, 1) = [0.0_R8P, 0.0_R8P]
poly_h(:, 2) = [1.9_R8P, 0.45_R8P]
poly_h(:, 3) = [4.6_R8P, 0.45_R8P]
poly_h(:, 4) = [4.6_R8P, 0.0_R8P]
call body_half%set_loop(poly_h, ios, msg)

! Top plate: horizontal knife-edge schlieren (odd symmetry in y) + turbulent base wake
do j = 1_I4P, NY
   y = ys(j) ; r = abs(y) ; s_sgn = merge(1.0_R8P, -1.0_R8P, y >= 0.0_R8P)
   do i = 1_I4P, NX
      x = xs(i)
      r_sh = max(x, 0.0_R8P) * tan(BETA)
      r_exp = 0.45_R8P + max(x - 1.9_R8P, 0.0_R8P) * 0.62_R8P
      r_neck = max(0.45_R8P - 0.14_R8P * max(x - 4.6_R8P, 0.0_R8P), 0.12_R8P)
      d_sh = merge(exp(-((r - r_sh) / 0.036_R8P)**2), 0.0_R8P, x >= 0.0_R8P)
      d_exp = merge(exp(-((r - r_exp) / 0.10_R8P)**2), 0.0_R8P, x >= 1.9_R8P)
      d_base = merge(exp(-((r - (0.45_R8P + 0.42_R8P * (x - 4.6_R8P))) / 0.075_R8P)**2), 0.0_R8P, x >= 4.6_R8P)
      w_turb = 0.0_R8P
      if (x > 4.6_R8P) then
         w_turb = 0.42_R8P * sin(14.0_R8P * x + 9.0_R8P * y) * cos(11.0_R8P * r - 5.0_R8P * x) * &
                  exp(-((r - r_neck) / 0.24_R8P)**2) * &
                  0.5_R8P * (1.0_R8P - tanh((r - 0.44_R8P) / 0.045_R8P)) * &
                  0.5_R8P * (1.0_R8P + tanh((x - 4.65_R8P) / 0.06_R8P))
      endif
      sch_photo(i, j) = 0.50_R8P + 0.46_R8P * tanh(1.8_R8P * (-s_sgn * (0.95_R8P * d_sh - 0.42_R8P * d_exp + &
                        0.45_R8P * d_base) + w_turb))
   enddo
enddo
call film_grain(sch_photo, amplitude=0.042_R8P, seed=259_I8P)
call vignette(sch_photo, strength=0.22_R8P)

! Bottom plate: upper half schlieren + supersonic velocity field with base recirculation eddies
do j = 1_I4P, NY_H
   y = yh(j)
   do i = 1_I4P, NX
      x = xs(i)
      r_sh = max(x, 0.0_R8P) * tan(BETA)
      r_exp = 0.45_R8P + max(x - 1.9_R8P, 0.0_R8P) * 0.62_R8P
      solid(i, j) = (x >= 0.0_R8P .and. x <= 1.9_R8P .and. y <= 0.45_R8P * x / 1.9_R8P) .or. &
                    (x > 1.9_R8P .and. x <= 4.6_R8P .and. y <= 0.45_R8P)
      wake(i, j) = (x > 4.62_R8P .and. x < 6.05_R8P .and. y < 0.44_R8P .and. (.not. solid(i, j)))
      d_sh = merge(exp(-((y - r_sh) / 0.036_R8P)**2), 0.0_R8P, x >= 0.0_R8P)
      d_exp = merge(exp(-((y - r_exp) / 0.10_R8P)**2), 0.0_R8P, x >= 1.9_R8P)
      sch_str(i, j) = 0.52_R8P + 0.42_R8P * tanh(1.7_R8P * (-0.9_R8P * d_sh + 0.35_R8P * d_exp))
      if (solid(i, j)) then
         u(i, j) = 0.0_R8P ; v(i, j) = 0.0_R8P
      elseif (x > 4.6_R8P .and. y < 0.44_R8P) then
         xr = x - 5.15_R8P ; yr = y - 0.22_R8P
         u(i, j) = -0.35_R8P + 0.95_R8P * (yr / 0.24_R8P) * exp(-(xr * xr / 0.32_R8P + yr * yr / 0.06_R8P)) + &
                   0.45_R8P * (y / 0.44_R8P)**2
         v(i, j) = -0.55_R8P * (xr / 0.45_R8P) * exp(-(xr * xr / 0.32_R8P + yr * yr / 0.06_R8P)) - &
                   0.12_R8P * exp(-((x - 4.6_R8P) / 0.5_R8P)**2)
         sch_str(i, j) = sch_str(i, j) + 0.18_R8P * sin(12.0_R8P * x + 11.0_R8P * y) * exp(-0.8_R8P * xr * xr) * &
                         0.5_R8P * (1.0_R8P - tanh((y - 0.41_R8P) / 0.035_R8P)) * &
                         0.5_R8P * (1.0_R8P + tanh((x - 4.65_R8P) / 0.05_R8P))
      else
         u(i, j) = 1.84_R8P - 0.22_R8P * merge(1.0_R8P, 0.0_R8P, x > 0.0_R8P .and. y < r_sh)
         v(i, j) = 0.44_R8P * merge(1.0_R8P, 0.0_R8P, x > 0.0_R8P .and. y < r_sh) * &
                   (1.0_R8P - 0.85_R8P * (0.5_R8P + 0.5_R8P * tanh((x - 1.9_R8P) / 0.14_R8P))) * &
                   exp(-0.45_R8P * max(y - 0.45_R8P, 0.0_R8P)) - &
                   0.14_R8P * merge(1.0_R8P, 0.0_R8P, x > 4.6_R8P .and. y < 0.85_R8P) * exp(-((y - 0.45_R8P) / 0.25_R8P)**2)
      endif
   enddo
enddo

!region plate
call seed_inflow_rake(-0.25_R8P, 0.04_R8P, 1.88_R8P, 18_I4P, seeds, cluster=1.45_R8P)
call trace_streamlines(u, v, ext, seeds, sl_in, direction='forward', mask=solid)
call trace_streamlines_even(u, v, ext, spacing=0.075_R8P, lines=sl_wake, mask=solid, &
                            active_mask=wake, existing=sl_in)

call plate_begin(fig, 960_I4P, 700_I4P, background='#111114', multiplot=.true.)
! Top half: photographic schlieren plate with grain & vignette
call fig%set_margin('l', 0.0_R8P, screen=.true.) ; call fig%set_margin('r', 1.0_R8P, screen=.true.)
call fig%set_margin('b', 0.505_R8P, screen=.true.) ; call fig%set_margin('t', 1.0_R8P, screen=.true.)
call fig%set_palette('gray') ; call fig%set_cbrange(0.0_R8P, 1.0_R8P)
call fig%set_xrange(-0.3_R8P, 6.2_R8P) ; call fig%set_yrange(-1.65_R8P, 1.65_R8P)
call fig%image(sch_photo, xs, ys)
call plate_body_overlay(fig, body_full, color='#08080a', mirror_y=.false.)
! Bottom half: schlieren + magenta power-clustered inflow & wake streamlines
call fig%next_panel()
call fig%set_margin('l', 0.0_R8P, screen=.true.) ; call fig%set_margin('r', 1.0_R8P, screen=.true.)
call fig%set_margin('b', 0.0_R8P, screen=.true.) ; call fig%set_margin('t', 0.495_R8P, screen=.true.)
call fig%set_palette('gray') ; call fig%set_cbrange(0.0_R8P, 1.0_R8P)
call fig%set_xrange(-0.3_R8P, 6.2_R8P) ; call fig%set_yrange(0.0_R8P, 1.95_R8P)
call fig%image(sch_str, xs, yh)
call fig%plot(sl_in%x, sl_in%y, with='lines', lc='#d500f9', lw=1.05_R8P)
call fig%plot(sl_wake%x, sl_wake%y, with='lines', lc='#e040fb', lw=0.85_R8P)
call plate_body_overlay(fig, body_half, color='#0c0c10', mirror_y=.false.)
call fig%save('cb_iris_schlieren_plate.png', iostat=ios, iomsg=msg)
!endregion plate
if (ios /= 0_I4P) error stop msg
endprogram cb_iris_schlieren_plate
