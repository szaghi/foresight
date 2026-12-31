call tf_plume%init(palette='gray', unit_distance=0.42_R8P)
call tf_plume%set_piecewise([0.0_R8P, 0.08_R8P, 0.32_R8P, 0.72_R8P, 1.0_R8P], &
                            [0.0_R8P, 0.0_R8P, 0.42_R8P, 0.82_R8P, 0.95_R8P])
! Warm sunlit cloud scatterer albedo so 100% of tonal relief comes from 3D T_light shadows + HG scattering
tf_plume%lut_rgb(1, :) = 0.98_R4P
tf_plume%lut_rgb(2, :) = 0.93_R4P
tf_plume%lut_rgb(3, :) = 0.84_R4P

call sc%init(width=960_I4P, height=640_I4P, background='#0d1524', ssao=.true., ssaa=.false., shadows=.true.)
call sc%set_camera([0.25_R8P, -4.45_R8P, 1.15_R8P], [0.05_R8P, 0.0_R8P, 0.05_R8P], fov_deg=34.0_R8P)
call sc%set_key_light([-0.82_R8P, 0.36_R8P, 0.44_R8P])
call sc%set_triad(on=.true., corner='bottom-left', size_px=46.0_R8P)
call sc%add_isosurface(occluder, color='#94a3b8', ambient=0.25_R8P, diffuse=0.70_R8P, specular=0.45_R8P)
call sc%add_volume(vol_plume, tf_plume, sample_step=0.28_R8P, shade=.false., use_fp32=.true., &
                   v_range=[0.0_R8P, 1.0_R8P], vol_shadows=.true., vol_shadow_strength=0.88_R8P, &
                   scattering_g=0.48_R8P)
call sc%save('cb_3d_vol_shadows.png', iostat=ios, iomsg=msg)
