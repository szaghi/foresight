call sc%init(width=520_I4P, height=340_I4P, background='#0f172a', ssao=.true., ssaa=.true.)
call sc%add_surface(body, color='#cbd5e1', specular=0.45_R8P, shininess=48.0_R8P)
call sc%add_isosurface(iso, palette='plasma', clim=[0.4_R8P, 1.2_R8P], opacity=0.92_R8P)
call sc%add_plane(sl, palette='vik', clim=[0.4_R8P, 1.2_R8P])
call sc%set_triad(.true., corner='bottom-left', size_px=34.0_R8P)

call sg%init(2_I4P, 2_I4P, width=1160_I4P, height=740_I4P, background='#0f172a', &
             title='Multi-View 3D Vortex Wake (Isometric, Top, Side & Front)', gap_px=4_I4P)
call sg%add_shared_colorbar(palette='plasma', clim=[0.4_R8P, 1.2_R8P], label='u / U_inf', position='right')

call sc%set_camera([4.6_R8P, -3.4_R8P, 2.2_R8P], [1.1_R8P, 0.0_R8P, 0.0_R8P], fov_deg=28.0_R8P)
call sg%set_panel(1_I4P, 1_I4P, sc, label='(a) Isometric')

call sc%set_camera([1.1_R8P, 0.0_R8P, 5.4_R8P], [1.1_R8P, 0.0_R8P, 0.0_R8P], up=[0.0_R8P, 1.0_R8P, 0.0_R8P], fov_deg=28.0_R8P)
call sg%set_panel(1_I4P, 2_I4P, sc, label='(b) Top (XY)')

call sc%set_camera([1.1_R8P, -5.2_R8P, 0.0_R8P], [1.1_R8P, 0.0_R8P, 0.0_R8P], up=[0.0_R8P, 0.0_R8P, 1.0_R8P], fov_deg=28.0_R8P)
call sg%set_panel(2_I4P, 1_I4P, sc, label='(c) Side (XZ)')

call sc%set_camera([5.4_R8P, 0.0_R8P, 0.0_R8P], [1.1_R8P, 0.0_R8P, 0.0_R8P], up=[0.0_R8P, 0.0_R8P, 1.0_R8P], fov_deg=28.0_R8P)
call sg%set_panel(2_I4P, 2_I4P, sc, label='(d) Downstream (YZ)')

call sg%save('cb_3d_multiview.png', iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
call sg%save('cb_3d_multiview.html', iostat=ios, iomsg=msg)
