call vol%revolve_slice(slice_xr, -1.2_R8P, 3.4_R8P / real(NX, R8P), full=.false.)
call vol%clean_body_radius(rb, skin_cells=2.2_R8P)
call vol%gaussian_blur(0.65_R8P)
gmax = vol%percentile(99.7_R8P, positive_only=.true.)
call vol%to_u8(gmax, k_log=12.0_R8P, fade_len=0.30_R8P, mirror_y=.true., mirror_z=.true.)

call tf%set_palette('inferno')
call tf%set_piecewise([0.0_R8P, 0.24_R8P, 0.50_R8P, 0.78_R8P, 1.0_R8P], &
                      [0.0_R8P, 0.0_R8P,  0.05_R8P, 0.14_R8P, 0.22_R8P])
call tf%add_gaussian_band(0.72_R8P, 0.18_R8P, 0.05_R8P)

call sc%init(width=1024_I4P, height=620_I4P, background='#ededf0', ssao=.true.)
call sc%set_camera([-4.6_R8P, -7.8_R8P, 4.4_R8P], [0.20_R8P, 0.15_R8P, -0.30_R8P], fov_deg=34.0_R8P)
call sc%add_surface(sphere, color='#e6c924', ambient=0.30_R8P, diffuse=0.70_R8P, specular=0.45_R8P, shininess=40.0_R8P)
call sc%add_plane(floor_pl, palette='magma', clim=[0.0_R8P, 1.0_R8P], ambient=0.92_R8P, diffuse=0.08_R8P, specular=0.0_R8P)
call sc%add_plane(wall_pl,  palette='vik',   clim=[0.0_R8P, 1.0_R8P], ambient=0.88_R8P, diffuse=0.12_R8P, specular=0.0_R8P)
call sc%add_volume(vol, tf, sample_step=0.45_R8P, shade=.true., cutaway=.true., &
                   cutaway_axis=1_I4P, cutaway_angle=80.0_R8P, cutaway_bow_only=.false.)

call plate_begin(fig, 1024_I4P, 620_I4P, background='#ededf0', multiplot=.true.)
call sc%embed_in_figure(fig, ios, msg)
call plate_colorbar_pill(fig, 0.02_R8P, 0.80_R8P, 0.26_R8P, 0.17_R8P, 'vik',   2.0_R8P, 9.0_R8P, 'Temperature (1e-3)')
call plate_colorbar_pill(fig, 0.72_R8P, 0.04_R8P, 0.26_R8P, 0.17_R8P, 'magma', 0.1_R8P, 30.0_R8P, 'Schlieren magnitude')
call fig%save('cb_adam_3d_composite.png', iostat=ios, iomsg=msg)
