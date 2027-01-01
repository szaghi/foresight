!< Tutorial 6.5: paraxial vs nonlinear curved-ray Gladstone-Dale optics and synthetic BOS.
!run tut6_05_curved_bos tut6_05_curved_bos
program tut6_05_curved_bos
use foresight, only : I4P, R4P, R8P, bos_background_pattern, bos_from_deflections, figure_object, &
                      optical_ray_result, optical_ray_spec, optical_raytrace_volume, schlieren_filter, volume_object
implicit none

integer(I4P), parameter       :: NV = 48_I4P, ND = 140_I4P
real(R8P)                     :: dx, x, y, z, r_sh, rho_v, uax(ND), vax(ND), du, dv
real(R8P), allocatable        :: sc_par(:,:), sc_curv(:,:), bg(:,:), bos_img(:,:), bos_diff(:,:)
integer(I4P)                  :: i, j, k, ios
character(len=:), allocatable :: msg
type(volume_object)           :: vol
type(optical_ray_spec)        :: sp
type(optical_ray_result)      :: r_par, r_curv
type(figure_object)           :: fig

! 1. Build a 3D spherical shock + dense core volume
dx = 2.0_R8P / real(NV, R8P)
call vol%init(NV, NV, NV, [-1.0_R8P, -1.0_R8P, -1.0_R8P], [dx, dx, dx])
do k = 1_I4P, NV
   z = -1.0_R8P + (real(k, R8P) - 0.5_R8P) * dx
   do j = 1_I4P, NV
      y = -1.0_R8P + (real(j, R8P) - 0.5_R8P) * dx
      do i = 1_I4P, NV
         x = -1.0_R8P + (real(i, R8P) - 0.5_R8P) * dx
         r_sh = sqrt(x * x + y * y + z * z)
         rho_v = 1.0_R8P + 0.9_R8P * exp(-((r_sh - 0.55_R8P) / 0.12_R8P)**2) + &
                 1.1_R8P * exp(-(r_sh / 0.25_R8P)**2)
         vol%v(i, j, k) = real(rho_v, R4P)
      enddo
   enddo
enddo

! 2. Compare paraxial LOS vs curved-ray Gladstone-Dale eikonal raytracing
sp%origin = [-0.3_R8P, 0.2_R8P, -2.0_R8P] ; sp%view_dir = [0.15_R8P, -0.1_R8P, 1.0_R8P]
sp%up = [0.0_R8P, 1.0_R8P, 0.0_R8P] ; sp%width = 2.0_R8P ; sp%height = 2.0_R8P
sp%nu = ND ; sp%nv = ND ; sp%gladstone_dale = 0.05_R8P ; sp%rho_ref = 1.0_R8P
sp%step_scale = 0.5_R8P ; sp%screen_distance = 1.2_R8P

sp%paraxial = .true.
call optical_raytrace_volume(vol, sp, r_par, ios, msg) ; if (ios /= 0_I4P) error stop msg
sp%paraxial = .false.
call optical_raytrace_volume(vol, sp, r_curv, ios, msg) ; if (ios /= 0_I4P) error stop msg

du = sp%width / real(ND, R8P) ; dv = sp%height / real(ND, R8P)
do i = 1_I4P, ND
   uax(i) = r_curv%extent(1) + (real(i, R8P) - 0.5_R8P) * du
   vax(i) = r_curv%extent(3) + (real(i, R8P) - 0.5_R8P) * dv
enddo

call schlieren_filter(hypot(r_par%eps_u, r_par%eps_v),   sc_par,  exp_map=.true., gain=5.0_R8P, invert=.true.)
call schlieren_filter(hypot(r_curv%eps_u, r_curv%eps_v), sc_curv, exp_map=.true., gain=5.0_R8P, invert=.true.)

! 3. Generate synthetic Background-Oriented Schlieren (BOS) speckle displacement plate
call bos_background_pattern(ND, ND, bg, dot_radius=1.4_R8P)
call bos_from_deflections(r_curv%eps_u, r_curv%eps_v, standoff=1.5_R8P, spacing_u=du, spacing_v=dv, &
                          bg_ref=bg, img_flow=bos_img)
bos_diff = abs(bos_img - bg)

call fig%init(width=1020_I4P, height=360_I4P)
call fig%set_multiplot(1_I4P, 3_I4P, title='Paraxial vs Curved-Ray Optics & Synthetic BOS')
call fig%set_title('Paraxial schlieren')
call fig%set_palette('gray') ; call fig%set_cbrange(0.0_R8P, 1.0_R8P) ; call fig%set_colorbox(.false.)
call fig%set_size(ratio=-1.0_R8P) ; call fig%image(sc_par, uax, vax)

call fig%next_panel()
call fig%set_title('Curved-ray schlieren')
call fig%set_palette('gray') ; call fig%set_cbrange(0.0_R8P, 1.0_R8P) ; call fig%set_colorbox(.false.)
call fig%set_size(ratio=-1.0_R8P) ; call fig%image(sc_curv, uax, vax)

call fig%next_panel()
call fig%set_title('BOS |flow - ref| speckle shift')
call fig%set_palette('inferno') ; call fig%set_cbrange(0.0_R8P, 0.8_R8P) ; call fig%set_colorbox(.false.)
call fig%set_size(ratio=-1.0_R8P) ; call fig%image(bos_diff, uax, vax)

call fig%save('tut6_05_curved_bos.png', iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
endprogram tut6_05_curved_bos
