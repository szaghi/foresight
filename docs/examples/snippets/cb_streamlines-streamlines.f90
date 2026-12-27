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
