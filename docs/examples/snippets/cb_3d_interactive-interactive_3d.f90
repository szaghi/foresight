call sc%init(width=960_I4P, height=600_I4P, background='#0f172a', ssao=.true., ssaa=.true.)
call sc%set_camera([4.6_R8P, -3.4_R8P, 2.2_R8P], [1.1_R8P, 0.0_R8P, 0.0_R8P], fov_deg=28.0_R8P)
call sc%set_title('Interactive WebGL 3D Wake (zero-CDN HTML)')
call sc%set_timestamp(time=2.40_R8P, unit='s')
call sc%add_surface(body, color='#cbd5e1', specular=0.45_R8P, shininess=48.0_R8P)
call sc%add_isosurface(iso, palette='plasma', clim=[0.4_R8P, 1.2_R8P], opacity=0.92_R8P)
call sc%add_plane(sl, palette='vik', clim=[0.4_R8P, 1.2_R8P])
call sc%add_colorbar(palette='plasma', clim=[0.4_R8P, 1.2_R8P], label='u / U_inf', position='right')
call sc%set_triad(.true., corner='bottom-left', size_px=44.0_R8P)

! Export the identical 3D scene as both static PNG and interactive WebGL HTML
call sc%save('cb_3d_interactive.png', iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
call sc%save('cb_3d_interactive.html', iostat=ios, iomsg=msg)
