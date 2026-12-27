call plate_begin(fig, 900_I4P, 420_I4P, background='#000000', multiplot=.true.)
call plate_split(fig, mach, sch, xs, ys, top_palette='magma', bot_palette='gray', &
                 top_range=[0.8_R8P, 2.2_R8P], bot_range=[0.0_R8P, 1.0_R8P])
call fig%plot(bx, by, with='lines', lc='#cccccc', lw=0.45_R8P)
call plate_body_overlay(fig, body, color='#9aa0a6', mirror_y=.true.)
call plate_colorbar_pill(fig, 0.02_R8P, 0.77_R8P, 0.30_R8P, 0.20_R8P, 'magma', 0.8_R8P, 2.2_R8P, 'Mach number')
call fig%save('cb_cfd_split.png')
