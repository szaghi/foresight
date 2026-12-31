!< Cookbook example: 2x2 comparison of linear paraxial shadowgraph vs nonlinear curved-ray Gladstone-Dale optical
!< raytracing (caustic irradiance focusing, curved deflection schlieren, and curved-ray OPL interferogram).
!run cb_optical_curved_caustic cb_optical_curved_caustic
program cb_optical_curved_caustic
use foresight, only : I4P, R4P, R8P, figure_object, gaussian_blur, interferogram_filter, optical_ray_result, &
                      optical_ray_spec, optical_raytrace_volume, schlieren_filter, shadowgraph_filter, volume_object

implicit none
integer(I4P), parameter :: NV = 80_I4P, ND = 240_I4P
real(R8P)               :: dx, x, y, z, r_sh, r_core, rho_v, uax(ND), vax(ND), du, dv
real(R8P)               :: lap(ND, ND), eps_mag(ND, ND)
real(R8P), allocatable  :: sh_lin(:,:), irr_disp(:,:), sc_curv(:,:), intf_curv(:,:)
integer(I4P)            :: i, j, k, ios
character(len=:), allocatable :: msg
type(volume_object)      :: vol
type(optical_ray_spec)   :: sp_par, sp_curv
type(optical_ray_result) :: r_par, r_curv
type(figure_object)      :: fig

! 3D supersonic spherical density shell + high-density refractive lens core in [-1, 1]^3
dx = 2.0_R8P / real(NV, R8P)
call vol%init(NV, NV, NV, [-1.0_R8P, -1.0_R8P, -1.0_R8P], [dx, dx, dx])
do k = 1_I4P, NV
   z = -1.0_R8P + (real(k, R8P) - 0.5_R8P) * dx
   do j = 1_I4P, NV
      y = -1.0_R8P + (real(j, R8P) - 0.5_R8P) * dx
      do i = 1_I4P, NV
         x = -1.0_R8P + (real(i, R8P) - 0.5_R8P) * dx
         r_sh = sqrt((x + 0.12_R8P)**2 + y * y + z * z)
         r_core = sqrt((x - 0.28_R8P)**2 + (y + 0.10_R8P)**2 + z * z)
         rho_v = 1.0_R8P + 0.85_R8P * exp(-((r_sh - 0.52_R8P) / 0.11_R8P)**2) + &
                 1.15_R8P * exp(-(r_core / 0.28_R8P)**2)
         vol%v(i, j, k) = real(rho_v, R4P)
      enddo
   enddo
enddo

!region curved_ray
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
!endregion curved_ray

du = sp_curv%width / real(ND, R8P) ; dv = sp_curv%height / real(ND, R8P)
do i = 1_I4P, ND
   uax(i) = r_curv%extent(1) + (real(i, R8P) - 0.5_R8P) * du
   vax(i) = r_curv%extent(3) + (real(i, R8P) - 0.5_R8P) * dv
enddo

! Paraxial shadowgraph from Laplacian of projected OPL
lap = 0.0_R8P
do j = 2_I4P, ND - 1_I4P
   do i = 2_I4P, ND - 1_I4P
      lap(i, j) = (r_par%opl(i + 1, j) - 2.0_R8P * r_par%opl(i, j) + r_par%opl(i - 1, j)) / (du * du) + &
                  (r_par%opl(i, j + 1) - 2.0_R8P * r_par%opl(i, j) + r_par%opl(i, j - 1)) / (dv * dv)
   enddo
enddo
call shadowgraph_filter(lap, sh_lin, tone='tanh', gain=1.8_R8P, blur_sigma=0.8_R8P)
call gaussian_blur(r_curv%irradiance, 0.9_R8P, irr_disp)
eps_mag = hypot(r_curv%eps_u, r_curv%eps_v)
call schlieren_filter(eps_mag, sc_curv, exp_map=.true., gain=5.0_R8P, invert=.true.)
call interferogram_filter(r_curv%opl, 0.008_R8P, 0.0_R8P, intf_curv)

call fig%init(width=1020_I4P, height=760_I4P)
call fig%set_multiplot(2_I4P, 2_I4P, title='Oblique Paraxial LOS vs Nonlinear Curved-Ray Gladstone-Dale Caustics')

call fig%set_title('Linear paraxial shadowgraph (oblique LOS)')
call fig%set_palette('gray') ; call fig%set_cbrange(0.0_R8P, 1.0_R8P) ; call fig%set_colorbox(.false.)
call fig%set_size(ratio=-1.0_R8P)
call fig%image(sh_lin, uax, vax)

call fig%next_panel()
call fig%set_title('Curved-ray caustic irradiance (RK4 splat)')
call fig%set_palette('inferno') ; call fig%set_cbrange(0.0_R8P, 3.0_R8P) ; call fig%set_colorbox(.false.)
call fig%set_size(ratio=-1.0_R8P)
call fig%image(irr_disp, uax, vax)

call fig%next_panel()
call fig%set_title('Curved-ray schlieren |eps| (inverted)')
call fig%set_palette('gray') ; call fig%set_cbrange(0.0_R8P, 1.0_R8P) ; call fig%set_colorbox(.false.)
call fig%set_size(ratio=-1.0_R8P)
call fig%image(sc_curv, uax, vax)

call fig%next_panel()
call fig%set_title('Curved-ray OPL interferogram')
call fig%set_palette('gray') ; call fig%set_cbrange(0.0_R8P, 1.0_R8P) ; call fig%set_colorbox(.false.)
call fig%set_size(ratio=-1.0_R8P)
call fig%image(intf_curv, uax, vax)

call fig%save('cb_optical_curved_caustic.png', iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
endprogram cb_optical_curved_caustic
