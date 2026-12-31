!< Cookbook example: Synthetic Background-Oriented Schlieren (BOS) — deterministic speckle background plate,
!< flow-distorted plate via curved-ray Gladstone-Dale deflections, direct difference, and displacement magnitude.
!run cb_optical_bos cb_optical_bos
program cb_optical_bos
use foresight, only : I4P, R4P, R8P, bos_background_pattern, bos_from_deflections, figure_object, &
                      optical_ray_result, optical_ray_spec, optical_raytrace_volume, volume_object

implicit none
integer(I4P), parameter :: NV = 72_I4P, ND = 240_I4P, ZX0 = 105_I4P, ZX1 = 184_I4P, ZY0 = 81_I4P, ZY1 = 160_I4P
real(R8P)               :: dx, x, y, z, r_sh, r_v1, r_v2, rho_v, du_w, dv_w
real(R8P)               :: uax(ND), vax(ND), diff_img(ND, ND), disp_mag(ND, ND)
real(R8P), allocatable  :: bg_ref(:,:), bg_flow(:,:), du_px(:,:), dv_px(:,:)
integer(I4P)            :: i, j, k, ios
character(len=:), allocatable :: msg
type(volume_object)      :: vol
type(optical_ray_spec)   :: sp
type(optical_ray_result) :: res
type(figure_object)      :: fig

! 3D supersonic bow-shock wave + twin vortex density perturbations in [-1, 1]^3
dx = 2.0_R8P / real(NV, R8P)
call vol%init(NV, NV, NV, [-1.0_R8P, -1.0_R8P, -1.0_R8P], [dx, dx, dx])
do k = 1_I4P, NV
   z = -1.0_R8P + (real(k, R8P) - 0.5_R8P) * dx
   do j = 1_I4P, NV
      y = -1.0_R8P + (real(j, R8P) - 0.5_R8P) * dx
      do i = 1_I4P, NV
         x = -1.0_R8P + (real(i, R8P) - 0.5_R8P) * dx
         r_sh = sqrt((x + 0.15_R8P)**2 + y * y + z * z)
         r_v1 = sqrt((x - 0.28_R8P)**2 + (y - 0.28_R8P)**2 + z * z)
         r_v2 = sqrt((x - 0.28_R8P)**2 + (y + 0.28_R8P)**2 + z * z)
         rho_v = 1.0_R8P + 0.75_R8P * exp(-((r_sh - 0.55_R8P) / 0.10_R8P)**2) + &
                 0.65_R8P * exp(-(r_v1 / 0.22_R8P)**2) - 0.55_R8P * exp(-(r_v2 / 0.22_R8P)**2)
         vol%v(i, j, k) = real(rho_v, R4P)
      enddo
   enddo
enddo

!region bos
sp%origin = [0.0_R8P, 0.0_R8P, -2.0_R8P] ; sp%view_dir = [0.0_R8P, 0.0_R8P, 1.0_R8P]
sp%width = 2.0_R8P ; sp%height = 2.0_R8P ; sp%nu = ND ; sp%nv = ND
sp%gladstone_dale = 0.025_R8P ; sp%rho_ref = 1.0_R8P ; sp%step_scale = 0.4_R8P
call optical_raytrace_volume(vol, sp, res, ios, msg)
if (ios /= 0_I4P) error stop msg

du_w = sp%width / real(ND, R8P) ; dv_w = sp%height / real(ND, R8P)
call bos_background_pattern(ND, ND, bg_ref, dot_radius=1.15_R8P, density=0.045_R8P)
call bos_from_deflections(res%eps_u, res%eps_v, standoff=0.48_R8P, spacing_u=du_w, spacing_v=dv_w, &
                          bg_ref=bg_ref, img_flow=bg_flow, du=du_px, dv=dv_px)
!endregion bos

do i = 1_I4P, ND
   uax(i) = res%extent(1) + (real(i, R8P) - 0.5_R8P) * du_w
   vax(i) = res%extent(3) + (real(i, R8P) - 0.5_R8P) * dv_w
enddo
diff_img = min(1.0_R8P, 1.6_R8P * abs(bg_flow - bg_ref))
disp_mag = hypot(du_px, dv_px)

call fig%init(width=1020_I4P, height=760_I4P)
call fig%set_multiplot(2_I4P, 2_I4P, title='Synthetic Background-Oriented Schlieren (BOS) Pipeline')

call fig%set_title('Reference speckle plate (3x shock zoom)')
call fig%set_palette('gray') ; call fig%set_cbrange(0.0_R8P, 1.0_R8P) ; call fig%set_colorbox(.false.)
call fig%set_size(ratio=-1.0_R8P)
call fig%image(bg_ref(ZX0:ZX1, ZY0:ZY1), uax(ZX0:ZX1), vax(ZY0:ZY1))

call fig%next_panel()
call fig%set_title('Flow-distorted BOS plate (3x shock zoom)')
call fig%set_palette('gray') ; call fig%set_cbrange(0.0_R8P, 1.0_R8P) ; call fig%set_colorbox(.false.)
call fig%set_size(ratio=-1.0_R8P)
call fig%image(bg_flow(ZX0:ZX1, ZY0:ZY1), uax(ZX0:ZX1), vax(ZY0:ZY1))

call fig%next_panel()
call fig%set_title('Direct BOS difference |flow - ref| (full field)')
call fig%set_palette('gray') ; call fig%set_cbrange(0.0_R8P, 1.0_R8P) ; call fig%set_colorbox(.false.)
call fig%set_size(ratio=-1.0_R8P)
call fig%image(diff_img, uax, vax)

call fig%next_panel()
call fig%set_title('Apparent BOS shift |du, dv| [px] (full field)')
call fig%set_palette('inferno') ; call fig%set_cbrange(0.0_R8P, 4.5_R8P) ; call fig%set_colorbox(.true.)
call fig%set_size(ratio=-1.0_R8P)
call fig%image(disp_mag, uax, vax)

call fig%save('cb_optical_bos.png', iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
endprogram cb_optical_bos
