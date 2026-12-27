call iso_q%extract_grid(q, lo + 0.5_R8P * sp, sp, level=0.45_R8P, color_field=hel, color_name='helicity')
call tf%set_iris_shock_preset(palette='magma', unit_distance=0.14_R8P)
call sc%init(width=960_I4P, height=560_I4P, background='#ffffff', ssao=.true.)
call sc%set_camera([-3.8_R8P, -5.2_R8P, 2.5_R8P], [2.4_R8P, 0.0_R8P, 0.0_R8P], fov_deg=30.0_R8P)
call sc%add_isosurface(iso_q, palette='coolwarm', clim=[-1.0_R8P, 1.0_R8P], specular=0.35_R8P)
call sc%add_volume(vol, tf, sample_step=0.45_R8P, shade=.true., cutaway=.true., &
                   cutaway_axis=1_I4P, cutaway_angle=100.0_R8P, cutaway_bow_only=.true.)
call sc%save('cb_volume_q_composite.png', ios, msg)
