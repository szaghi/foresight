call surface_cp_cf(verts, tris, p_vert, u_off, dn, p_inf, q_inf, mu, loads, &
                   order=3_I4P, s_ref=PI * AY * AZ, l_ref=2.0_R8P * AX, iso_cp=wall_cp)
call trace_surface_streamlines(verts, tris, loads%tau_vert, seeds, oil_lines, ribbons=ribbons, &
                               step=0.05_R8P, max_steps=120_I4P, direction='forward', &
                               ribbon_width=0.011_R8P, normal_offset=0.006_R8P)
