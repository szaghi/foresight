call iso%extract_mesh(mesh, 'q_criterion(u,v,w)', level=0.22_R8P, iostat=ios, iomsg=msg, &
                      color_expr='vorticity(u,v,w)', color_name='vorticity')
call sc%init(width=800_I4P, height=560_I4P, background='#ffffff', ssao=.true., ssaa=.true.)
call sc%set_camera([12.5_R8P, -9.5_R8P, 7.5_R8P], [PI, PI, PI], fov_deg=32.0_R8P)
call sc%add_isosurface(iso, palette='viridis', specular=0.35_R8P, shininess=36.0_R8P)
call sc%save('cb_q_isosurface.png', ios, msg)
