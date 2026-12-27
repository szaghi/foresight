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
