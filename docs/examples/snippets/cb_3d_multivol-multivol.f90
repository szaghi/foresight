call tf_shock%init(palette='inferno', unit_distance=0.22_R8P)
call tf_shock%set_piecewise([0.0_R8P, 0.14_R8P, 1.0_R8P], [0.0_R8P, 0.0_R8P, 0.10_R8P])
call tf_shock%add_gaussian_band(center=0.45_R8P, peak=0.26_R8P, width=0.11_R8P)
call tf_shock%add_gaussian_band(center=0.82_R8P, peak=0.78_R8P, width=0.13_R8P)

call tf_wake%init(palette='oslo', unit_distance=0.22_R8P)
call tf_wake%set_piecewise([0.0_R8P, 0.16_R8P, 0.48_R8P, 1.0_R8P], [0.0_R8P, 0.0_R8P, 0.34_R8P, 0.80_R8P])

call sc%init(width=960_I4P, height=640_I4P, background='#0b1018', ssao=.true., ssaa=.false.)
call sc%set_camera([3.2_R8P, -5.0_R8P, 2.4_R8P], [0.35_R8P, 0.0_R8P, 0.0_R8P], fov_deg=34.0_R8P)
call sc%set_triad(on=.true., corner='bottom-left', size_px=48.0_R8P)
call sc%set_scalebar(on=.true., length=1.0_R8P, unit='D', corner='bottom-right')
call sc%add_isosurface(capsule, color='#a6b3c2', ambient=0.35_R8P, diffuse=0.65_R8P, specular=0.45_R8P)
call sc%add_volume(vol_shock, tf_shock, sample_step=0.28_R8P, use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P], &
                   cutaway=.true., cutaway_axis=1_I4P, cutaway_angle=105.0_R8P, cutaway_bow_only=.false.)
call sc%add_volume(vol_wake, tf_wake, sample_step=0.28_R8P, use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P])
call sc%save('cb_3d_multivol.png', iostat=ios, iomsg=msg)
