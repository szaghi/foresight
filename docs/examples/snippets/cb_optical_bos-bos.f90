sp%origin = [0.0_R8P, 0.0_R8P, -2.0_R8P] ; sp%view_dir = [0.0_R8P, 0.0_R8P, 1.0_R8P]
sp%width = 2.0_R8P ; sp%height = 2.0_R8P ; sp%nu = ND ; sp%nv = ND
sp%gladstone_dale = 0.025_R8P ; sp%rho_ref = 1.0_R8P ; sp%step_scale = 0.4_R8P
call optical_raytrace_volume(vol, sp, res, ios, msg)
if (ios /= 0_I4P) error stop msg

du_w = sp%width / real(ND, R8P) ; dv_w = sp%height / real(ND, R8P)
call bos_background_pattern(ND, ND, bg_ref, dot_radius=1.15_R8P, density=0.045_R8P)
call bos_from_deflections(res%eps_u, res%eps_v, standoff=0.48_R8P, spacing_u=du_w, spacing_v=dv_w, &
                          bg_ref=bg_ref, img_flow=bg_flow, du=du_px, dv=dv_px)
