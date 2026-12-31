call sc%init(width=800_I4P, height=560_I4P, background='#0f172a', ssao=.true., ssaa=.true.)
call sc%set_camera([2.9_R8P, -2.5_R8P, 1.9_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=34.0_R8P)
call sc%add_surface(core, color='#cbd5e1')
call sc%add_isosurface(iso_in,  color='#38bdf8', opacity=0.52_R8P)
call sc%add_isosurface(iso_out, color='#f59e0b', opacity=0.22_R8P)
call sc%add_volume(vol, tf, sample_step=0.45_R8P, use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P], &
                   cutaway=.true., cutaway_angle=85.0_R8P, cutaway_bow_only=.false.)
call sc%set_triad(on=.true., corner='bl', size_px=54.0_R8P)
call sc%save('cb_3d_kbuf_volume.png', ios, msg)
