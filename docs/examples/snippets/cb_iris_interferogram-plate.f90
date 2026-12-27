call interferogram_filter(rho, fringe=0.068_R8P, rho_ref=RHO_REF, out=inf)
call film_grain(inf, amplitude=0.018_R8P, seed=256_I8P)

call plate_begin(fig, 820_I4P, 660_I4P, background='#ffffff')
call fig%set_palette('gray')
call fig%set_cbrange(0.0_R8P, 1.0_R8P)
call fig%image(inf, xs, ys)
call plate_body_overlay(fig, wedge, color='#1b1d20', mirror_y=.false.)
call fig%save('cb_iris_interferogram.png', iostat=ios, iomsg=msg)
