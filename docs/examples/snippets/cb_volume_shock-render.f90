call vol%revolve_slice(slice_xr, -0.4_R8P, S, full=.false.)
call vol%clean_body_radius(rb, skin_cells=2.5_R8P)
call vol%gaussian_blur(0.65_R8P)
gmax = vol%percentile(99.8_R8P, positive_only=.true.)
call vol%to_u8(gmax, k_log=20.0_R8P, fade_len=0.6_R8P, mirror_y=.true., mirror_z=.true.)
call vol%detect_bow_band(gmax, rb=rb, threshold=0.12_R8P, min_offset=0.15_R8P, width=0.30_R8P, mirrored=.true.)

call tf%set_iris_shock_preset(palette='magma')
call sc%init(width=960_I4P, height=560_I4P, background='#ffffff', ssao=.true.)
call sc%set_camera([-5.2_R8P, -6.2_R8P, 2.8_R8P], [2.6_R8P, 0.0_R8P, 0.0_R8P], fov_deg=30.0_R8P)
call sc%add_surface(body, color='#5a5a5a', specular=0.40_R8P, shininess=36.0_R8P)
call sc%add_volume(vol, tf, sample_step=0.4_R8P, shade=.true., cutaway=.true., &
                   cutaway_axis=1_I4P, cutaway_angle=90.0_R8P, cutaway_bow_only=.true.)
call sc%save('cb_volume_shock.png', ios, msg)
