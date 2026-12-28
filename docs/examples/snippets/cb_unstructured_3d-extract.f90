call iso%extract_unstructured(um, 'q_criterion(u, v, w)', 0.35_R8P, ios, msg, color_expr='sqrt(u**2+v**2+w**2)')
if (ios /= 0_I4P) error stop msg
call slice_unstructured(um, 'vorticity(u, v, w)', sl_bot, normal=3_I4P, position=0.05_R8P, points=160_I4P, &
                        iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg

do i = 1_I4P, 12_I4P
   ang = 2.0_R8P * PI * real(i - 1_I4P, R8P) / 12.0_R8P
   seeds(:, i) = [PI + 1.4_R8P * cos(ang), PI + 1.4_R8P * sin(ang), PI + 0.5_R8P * sin(2.0_R8P * ang)]
enddo
call trace_unstructured_streamlines_3d(um, 'u', 'v', 'w', seeds, sl3d, ios, msg, direction='both', &
                                       step=0.08_R8P, max_length=6.0_R8P)
call streamlines_to_tubes(sl3d, 0.045_R8P, tubes, n_sides=10_I4P)

call sc%init(width=1000_I4P, height=680_I4P, background='#f8f9fb', ssao=.true., ssaa=.true.)
call sc%set_camera([10.5_R8P, -6.2_R8P, 8.2_R8P], [PI, PI, PI], up=[0.0_R8P, 0.0_R8P, 1.0_R8P], fov_deg=34.0_R8P)
call sc%add_plane(sl_bot, palette='inferno')
call sc%add_isosurface(iso, palette='viridis', specular=0.35_R8P)
call sc%add_isosurface(tubes, color='#e6550d', specular=0.4_R8P)
call sc%save('cb_unstructured_3d.png', ios, msg)
