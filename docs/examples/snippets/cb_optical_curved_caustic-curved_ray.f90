! Linear paraxial oblique LOS vs nonlinear RK4 curved-ray Gladstone-Dale raytracing
sp_par%origin = [-0.45_R8P, 0.25_R8P, -2.2_R8P] ; sp_par%view_dir = [0.20_R8P, -0.10_R8P, 1.0_R8P]
sp_par%up = [0.0_R8P, 1.0_R8P, 0.0_R8P] ; sp_par%width = 2.0_R8P ; sp_par%height = 2.0_R8P
sp_par%nu = ND ; sp_par%nv = ND ; sp_par%gladstone_dale = 0.055_R8P ; sp_par%rho_ref = 1.0_R8P
sp_par%step_scale = 0.4_R8P ; sp_par%screen_distance = 1.45_R8P ; sp_par%paraxial = .true.
call optical_raytrace_volume(vol, sp_par, r_par, ios, msg)
if (ios /= 0_I4P) error stop msg

sp_curv = sp_par ; sp_curv%paraxial = .false.
call optical_raytrace_volume(vol, sp_curv, r_curv, ios, msg)
if (ios /= 0_I4P) error stop msg
