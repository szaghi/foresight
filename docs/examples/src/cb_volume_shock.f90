program cb_volume_shock
!run cb_volume_shock cb_volume_shock
use foresight, only : scene3d_object, surface_object, transfer_function_object, volume_object, I4P, R8P
implicit none
integer(I4P), parameter :: NX = 160_I4P, NR = 96_I4P
real(R8P),    parameter :: S = 0.045_R8P, PI = acos(-1.0_R8P)
real(R8P)               :: slice_xr(NX, NR), rb(NX), x, r, r_sh, gmax
type(volume_object)     :: vol
type(surface_object)    :: body
type(transfer_function_object) :: tf
type(scene3d_object)    :: sc
real(R8P), allocatable  :: tv(:,:,:)
integer(I4P)            :: i, j, ios
character(len=:), allocatable :: msg

do i = 1_I4P, NX
   x = -0.4_R8P + (real(i, R8P) - 0.5_R8P) * S
   if (x >= 0.0_R8P .and. x <= 1.2_R8P) then
      rb(i) = 0.48_R8P * (x / 1.2_R8P)**0.7_R8P
   elseif (x > 1.2_R8P .and. x <= 3.6_R8P) then
      rb(i) = 0.48_R8P
   else
      rb(i) = 0.0_R8P
   endif
   do j = 1_I4P, NR
      r = (real(j, R8P) - 0.5_R8P) * S
      if (x >= -0.08_R8P) then
         r_sh = 0.14_R8P + 0.56_R8P * max(x + 0.08_R8P, 0.0_R8P)**0.88_R8P
         slice_xr(i, j) = exp(-((r - r_sh) / 0.085_R8P)**2) + &
                          0.55_R8P * exp(-((r - (0.48_R8P + 0.48_R8P * max(x - 3.6_R8P, 0.0_R8P))) / 0.11_R8P)**2) * &
                          merge(1.0_R8P, 0.0_R8P, x > 3.5_R8P) + &
                          0.62_R8P * exp(-(r / 0.42_R8P)**2) * (0.65_R8P + 0.35_R8P * sin(5.0_R8P * x)**2) * &
                          merge(1.0_R8P, 0.0_R8P, x > 3.6_R8P)
      else
         slice_xr(i, j) = 0.0_R8P
      endif
   enddo
enddo

! Build triangulated axisymmetric projectile body
call make_projectile_stl(tv)
call body%set_triangles(tv, ios, msg)

!region render
call vol%revolve_slice(slice_xr, -0.4_R8P, S, full=.false.)
call vol%clean_body_radius(rb, skin_cells=2.5_R8P)
call vol%gaussian_blur(0.65_R8P)
gmax = vol%percentile(99.8_R8P, positive_only=.true.)
call vol%to_u8(gmax, k_log=20.0_R8P, fade_len=0.6_R8P, mirror_y=.true., mirror_z=.true.)
call vol%detect_bow_band(gmax, rb=rb, threshold=0.12_R8P, min_offset=0.15_R8P, width=0.30_R8P, mirrored=.true.)

call tf%set_iris_shock_preset(palette='magma')
call sc%init(width=960_I4P, height=560_I4P, background='#ffffff', ssao=.true.)
call sc%set_camera([-5.2_R8P, -6.2_R8P, 2.8_R8P], [2.6_R8P, 0.0_R8P, 0.0_R8P], fov_deg=30.0_R8P)
call sc%add_surface(body, color='#5a5a5a', specular=0.40_R8P, shininess=36.0_R8P)
call sc%add_volume(vol, tf, sample_step=0.4_R8P, shade=.true., cutaway=.true., &
                   cutaway_axis=1_I4P, cutaway_angle=90.0_R8P, cutaway_bow_only=.true.)
call sc%save('cb_volume_shock.png', ios, msg)
!endregion render
if (ios /= 0_I4P) error stop msg

contains
   subroutine make_projectile_stl(tris)
   real(R8P), allocatable, intent(out) :: tris(:,:,:)
   integer(I4P), parameter :: NX_B = 24_I4P, NTH = 32_I4P
   real(R8P)               :: xs(NX_B + 1), rs(NX_B + 1), th0, th1, r0, r1, x0, x1
   integer(I4P)            :: ix, it, nt

   do ix = 1_I4P, NX_B + 1_I4P
      xs(ix) = 3.6_R8P * real(ix - 1_I4P, R8P) / real(NX_B, R8P)
      if (xs(ix) <= 1.2_R8P) then
         rs(ix) = 0.48_R8P * (xs(ix) / 1.2_R8P)**0.7_R8P
      else
         rs(ix) = 0.48_R8P
      endif
   enddo
   allocate(tris(3, 3, 2_I4P * NX_B * NTH + NTH))
   nt = 0_I4P
   do ix = 1_I4P, NX_B
      x0 = xs(ix) ; x1 = xs(ix + 1_I4P) ; r0 = rs(ix) ; r1 = rs(ix + 1_I4P)
      do it = 1_I4P, NTH
         th0 = 2.0_R8P * PI * real(it - 1_I4P, R8P) / real(NTH, R8P)
         th1 = 2.0_R8P * PI * real(it, R8P) / real(NTH, R8P)
         nt = nt + 1_I4P
         tris(:, 1, nt) = [x0, r0 * cos(th0), r0 * sin(th0)]
         tris(:, 2, nt) = [x1, r1 * cos(th0), r1 * sin(th0)]
         tris(:, 3, nt) = [x1, r1 * cos(th1), r1 * sin(th1)]
         nt = nt + 1_I4P
         tris(:, 1, nt) = [x0, r0 * cos(th0), r0 * sin(th0)]
         tris(:, 2, nt) = [x1, r1 * cos(th1), r1 * sin(th1)]
         tris(:, 3, nt) = [x0, r0 * cos(th1), r0 * sin(th1)]
      enddo
   enddo
   do it = 1_I4P, NTH
      th0 = 2.0_R8P * PI * real(it - 1_I4P, R8P) / real(NTH, R8P)
      th1 = 2.0_R8P * PI * real(it, R8P) / real(NTH, R8P)
      nt = nt + 1_I4P
      tris(:, 1, nt) = [3.6_R8P, 0.0_R8P, 0.0_R8P]
      tris(:, 2, nt) = [3.6_R8P, 0.48_R8P * cos(th0), 0.48_R8P * sin(th0)]
      tris(:, 3, nt) = [3.6_R8P, 0.48_R8P * cos(th1), 0.48_R8P * sin(th1)]
   enddo
   endsubroutine make_projectile_stl
endprogram cb_volume_shock
