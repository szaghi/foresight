call sc%init(width=800_I4P, height=560_I4P, background='#0f172a', ssao=.false.)
call sc%set_camera([2.9_R8P, -2.5_R8P, 1.9_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=35.0_R8P)
! Coarse level-0 outer shock + fine level-1 refined core (automatically masks coarse inside [-0.5, 0.5]^3)
call sc%add_volume(v_coarse, tf_amr, sample_step=0.45_R8P, use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P], &
                   cutaway=.true., cutaway_angle=85.0_R8P, cutaway_bow_only=.false., amr_level=0_I4P)
call sc%add_volume(v_fine,   tf_amr, sample_step=0.40_R8P, use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P], &
                   amr_level=1_I4P)
! Overlapping secondary scalar plume composited via order-invariant additive Beer-Lambert optical-depth mixing
call sc%add_volume(v_plume,  tf_plume, sample_step=0.45_R8P, use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P], &
                   amr_level=0_I4P)
call sc%set_axes_box(on=.true., bmin=[-1.2_R8P, -1.2_R8P, -1.2_R8P], bmax=[1.2_R8P, 1.2_R8P, 1.2_R8P], &
                     color='#94a3b8')
call sc%set_triad(on=.true., corner='bl', size_px=54.0_R8P)
call sc%save('cb_insitu_amr_composite.png', ios, msg)
