program cb_streamlines
!run cb_streamlines cb_streamlines
use foresight, only : figure_object, seed_inflow_rake, streamline_set, trace_streamlines, trace_streamlines_even, I4P, R8P
implicit none
integer(I4P), parameter :: NX = 160_I4P, NY = 100_I4P
real(R8P),    parameter :: PI = acos(-1.0_R8P), R = 0.65_R8P
type(figure_object)     :: fig
type(streamline_set)    :: sl_in, sl_wake
real(R8P)               :: ext(4), xs(NX), ys(NY), u(NX, NY), v(NX, NY), speed(NX, NY)
real(R8P)               :: bx(65), by(65), x, y, r2, r4, xr, yr, th
real(R8P), allocatable  :: seeds(:,:)
logical                 :: solid(NX, NY), wake(NX, NY)
integer(I4P)            :: i, j

ext = [-2.5_R8P, 4.5_R8P, -2.0_R8P, 2.0_R8P]
do i = 1_I4P, NX
   xs(i) = ext(1) + (real(i, R8P) - 0.5_R8P) * (ext(2) - ext(1)) / real(NX, R8P)
enddo
do j = 1_I4P, NY
   ys(j) = ext(3) + (real(j, R8P) - 0.5_R8P) * (ext(4) - ext(3)) / real(NY, R8P)
enddo
do j = 1_I4P, NY
   y = ys(j)
   do i = 1_I4P, NX
      x = xs(i)
      r2 = x * x + y * y
      solid(i, j) = r2 <= R * R
      wake(i, j) = x > 0.7_R8P .and. x < 3.6_R8P .and. abs(y) < 0.95_R8P .and. (.not. solid(i, j))
      if (solid(i, j)) then
         u(i, j) = 0.0_R8P ; v(i, j) = 0.0_R8P
      else
         r4 = max(r2 * r2, 1.0e-4_R8P)
         u(i, j) = 1.0_R8P - R * R * (x * x - y * y) / r4
         v(i, j) = -2.0_R8P * R * R * x * y / r4
         ! Counter-rotating wake eddy pair downstream of cylinder
         xr = x - 1.65_R8P ; yr = abs(y) - 0.36_R8P
         u(i, j) = u(i, j) - 0.75_R8P * sign(1.0_R8P, y) * yr * exp(-2.4_R8P * (xr * xr + yr * yr))
         v(i, j) = v(i, j) + 0.75_R8P * sign(1.0_R8P, y) * xr * exp(-2.4_R8P * (xr * xr + yr * yr))
      endif
      speed(i, j) = hypot(u(i, j), v(i, j))
   enddo
enddo
!region streamlines
call seed_inflow_rake(-2.4_R8P, -1.85_R8P, 1.85_R8P, 20_I4P, seeds, cluster=1.0_R8P)
call trace_streamlines(u, v, ext, seeds, sl_in, direction='forward', mask=solid)
call trace_streamlines_even(u, v, ext, spacing=0.28_R8P, lines=sl_wake, mask=solid, &
                            active_mask=wake, existing=sl_in)

call fig%init(width=640_I4P, height=380_I4P)
call fig%set_palette('viridis')
call fig%set_title('2D RK4 streamlines: inflow rake + Jobard-Lefer wake')
call fig%set_xlabel('$x/D$') ; call fig%set_ylabel('$y/D$')
call fig%set_size(ratio=-1.0_R8P)
call fig%image(speed, xs, ys)
call fig%plot(sl_in%x, sl_in%y, with='lines', lc='white', lw=1.0_R8P)
call fig%plot(sl_wake%x, sl_wake%y, with='lines', lc='#ffe082', lw=1.0_R8P)
do i = 1_I4P, 65_I4P
   th = 2.0_R8P * PI * real(i - 1_I4P, R8P) / 64.0_R8P
   bx(i) = R * cos(th) ; by(i) = R * sin(th)
enddo
call fig%plot(bx, by, with='filledcurves', lc='#1c1e24', fs='solid 1')
call fig%save('cb_streamlines.svg')
!endregion streamlines
endprogram cb_streamlines
