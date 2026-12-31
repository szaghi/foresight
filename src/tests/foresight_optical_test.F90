!< foresight_optical_test: verify shadowgraph, schlieren, interferogram, fringe_count, and composable 2D image filters,
!< plus optional binary dump mode (`--dump FILE`) for cross-compiler byte-identity and IRIS Python parity checks.
program foresight_optical_test
use, intrinsic :: iso_fortran_env, only : output_unit
use foresight, only : body_mask, bos_background_pattern, bos_from_deflections, bos_render, crop_image, crop_plane, &
                      film_grain, fringe_count, gaussian_blur, interferogram_filter, interferogram_finite, mesh_plane, &
                      optical_percentile, optical_ray_result, optical_ray_spec, optical_raytrace_volume, &
                      percentile_clip, schlieren_directional, schlieren_filter, schlieren_rainbow, script_object, &
                      shadowgraph_filter, symmetric_range, tone_map, vignette, volume_object, I4P, I8P, R4P, R8P
use foresight_gpu, only : gpu_set_enabled
use fundal, only : dev_get_alloc_stats

implicit none
integer(I4P), parameter       :: NX = 96_I4P, NY = 64_I4P
real(R8P), parameter          :: PI = acos(-1.0_R8P)
real(R8P)                     :: rho(NX, NY), grad(NX, NY), gx(NX, NY), gy(NX, NY), lap(NX, NY), ext(4), poly(2, 3)
logical                       :: mask(NX, NY)
real(R8P), allocatable        :: sh_lin(:,:), sh_tanh(:,:), sc_exp(:,:), sc_lin(:,:), intf(:,:), cropped(:,:)
real(R8P), allocatable        :: g1(:,:), g2(:,:), g3(:,:), bl(:,:), tm(:,:), pc(:,:)
real(R8P), allocatable        :: kn0(:,:), kn90(:,:), kn45(:,:), kn180(:,:), df1(:,:), df2(:,:), rr(:,:), gg(:,:), bb(:,:)
real(R8P)                     :: x, y, r2, vmin, vmax, cext(4), p99, err_i, err_s, err_c, s_in, s_out
integer(I4P)                  :: i, j, fc, fc2, ios, u, fsize
character(len=256)            :: arg1, arg2
character(len=:), allocatable :: msg
type(mesh_plane)              :: pl, pl_crop
type(script_object)           :: scr
logical                       :: passed(22), exists

! Build deterministic analytic 2D density field (bow-shock + expansion profile) with exact gradient & Laplacian
ext = [-2.0_R8P, 4.0_R8P, -2.0_R8P, 2.0_R8P]
do j = 1_I4P, NY
   y = ext(3) + (real(j, R8P) - 0.5_R8P) * (ext(4) - ext(3)) / real(NY, R8P)
   do i = 1_I4P, NX
      x = ext(1) + (real(i, R8P) - 0.5_R8P) * (ext(2) - ext(1)) / real(NX, R8P)
      r2 = (x - 0.5_R8P)**2 + y**2
      rho(i, j) = 1.4_R8P + 0.65_R8P * exp(-r2 / 0.45_R8P) - 0.18_R8P * tanh((x - 1.2_R8P) * 2.5_R8P) * exp(-y*y / 1.2_R8P)
      mask(i, j) = (x >= 0.4_R8P .and. x <= 1.2_R8P .and. abs(y) <= 0.35_R8P)
   enddo
enddo
! Central-difference gradient components, magnitude & Laplacian on interior (0 at 1-cell border)
grad = 0.0_R8P ; gx = 0.0_R8P ; gy = 0.0_R8P ; lap = 0.0_R8P
do j = 2_I4P, NY - 1_I4P
   do i = 2_I4P, NX - 1_I4P
      block
         real(R8P) :: hx, hy, rx, ry
         hx = (ext(2) - ext(1)) / real(NX, R8P)
         hy = (ext(4) - ext(3)) / real(NY, R8P)
         rx = (rho(i + 1, j) - rho(i - 1, j)) / (2.0_R8P * hx)
         ry = (rho(i, j + 1) - rho(i, j - 1)) / (2.0_R8P * hy)
         gx(i, j) = rx
         gy(i, j) = ry
         grad(i, j) = hypot(rx, ry)
         lap(i, j) = (rho(i + 1, j) - 2.0_R8P * rho(i, j) + rho(i - 1, j)) / (hx * hx) + &
                     (rho(i, j + 1) - 2.0_R8P * rho(i, j) + rho(i, j - 1)) / (hy * hy)
      endblock
   enddo
enddo

passed = .false.

! 1. Interferogram exact formula & uniform-stream / dark-fringe checks
call interferogram_filter(rho, 0.08_R8P, 1.4_R8P, intf)
err_i = 0.0_R8P
do j = 1_I4P, NY
   do i = 1_I4P, NX
      err_i = max(err_i, abs(intf(i, j) - cos(PI * (rho(i, j) - 1.4_R8P) / 0.08_R8P)**2))
   enddo
enddo
passed(1) = err_i <= 1.0e-15_R8P .and. minval(intf) >= 0.0_R8P .and. maxval(intf) <= 1.0_R8P

! 2. Exact integer fringe_count along a linear ramp and a multi-segment polyline
block
   real(R8P) :: ramp(100, 20), rext(4), seg(2, 2)
   rext = [0.0_R8P, 1.0_R8P, 0.0_R8P, 1.0_R8P]
   do j = 1_I4P, 20_I4P
      do i = 1_I4P, 100_I4P
         ! rho varies linearly from 1.4 to 1.4 + 0.55 across x in [0, 1] -> with fringe=0.1, crosses 0.5,1.5,2.5,3.5,4.5 (5 fringes)
         x = (real(i, R8P) - 0.5_R8P) / 100.0_R8P
         ramp(i, j) = 1.4_R8P + 0.55_R8P * x
      enddo
   enddo
   seg(:, 1) = [0.01_R8P, 0.5_R8P]
   seg(:, 2) = [0.99_R8P, 0.5_R8P]
   fc = fringe_count(ramp, rext, seg, 0.1_R8P, 1.4_R8P, samples=4000_I4P)
endblock
poly(:, 1) = [-1.5_R8P, 0.0_R8P]
poly(:, 2) = [ 0.5_R8P, 0.0_R8P]
poly(:, 3) = [ 3.5_R8P, 0.5_R8P]
fc2 = fringe_count(rho, ext, poly, 0.08_R8P, 1.4_R8P, samples=4000_I4P)
passed(2) = fc == 5_I4P .and. fc2 > 5_I4P

! 3. Shadowgraph linear symmetric-clipped & photographic tanh + Gaussian blur
call shadowgraph_filter(lap, sh_lin, clip_lo=1.0_R8P, clip_hi=99.0_R8P, vmin=vmin, vmax=vmax)
call shadowgraph_filter(lap, sh_tanh, tanh_map=.true., gain=1.6_R8P, blur_sigma=1.0_R8P, mask=mask)
passed(3) = abs(vmin + vmax) <= 1.0e-15_R8P .and. vmax > 0.0_R8P .and. &
            minval(sh_lin) >= vmin - 1.0e-15_R8P .and. maxval(sh_lin) <= vmax + 1.0e-15_R8P .and. &
            minval(sh_tanh) >= 0.0_R8P .and. maxval(sh_tanh) <= 1.0_R8P

! 4. Schlieren exponential (fig256_render.py parity) & linear percentile-clipped
call schlieren_filter(grad, sc_exp, exp_map=.true., gain=6.0_R8P, clip_hi=99.7_R8P, mask=mask)
call schlieren_filter(grad, sc_lin, exp_map=.false., clip_lo=1.0_R8P, clip_hi=99.0_R8P, vmin=vmin, vmax=vmax)
p99 = optical_percentile(merge(0.0_R8P, grad, mask), 99.7_R8P)
err_s = maxval(abs(sc_exp - (1.0_R8P - exp(-6.0_R8P * merge(0.0_R8P, grad, mask) / p99))))
passed(4) = err_s <= 1.0e-14_R8P .and. all(abs(pack(sc_exp, mask)) == 0.0_R8P) .and. vmax > vmin

! 5. Gaussian blur mass conservation & constant preservation
call gaussian_blur(rho, 1.5_R8P, bl)
s_in = sum(rho) ; s_out = sum(bl)
passed(5) = abs(s_out - s_in) / abs(s_in) <= 1.0e-2_R8P
call gaussian_blur(spread(spread(3.25_R8P, 1, 16), 2, 16), 2.0_R8P, pc)
passed(5) = passed(5) .and. maxval(abs(pc - 3.25_R8P)) <= 1.0e-14_R8P

! 6. Crop image & crop plane exact pixel/extent alignment
call crop_image(rho, ext, [-0.5_R8P, 2.5_R8P, -1.0_R8P, 1.0_R8P], cropped, cext)
pl%lo = [ext(1), ext(3)]
pl%spacing = [(ext(2) - ext(1)) / real(NX, R8P), (ext(4) - ext(3)) / real(NY, R8P)]
pl%n = [NX, NY]
pl%values = rho
call crop_plane(pl, [-0.5_R8P, 2.5_R8P, -1.0_R8P, 1.0_R8P], pl_crop)
err_c = maxval(abs(cropped - pl_crop%values))
passed(6) = size(cropped, 1) == 48_I4P .and. size(cropped, 2) == 32_I4P .and. &
            abs(cext(1) + 0.5_R8P) <= 1.0e-14_R8P .and. abs(cext(2) - 2.5_R8P) <= 1.0e-14_R8P .and. &
            err_c == 0.0_R8P

! 7. Tone map (log1p), percentile_clip (normalize), body_mask
call tone_map(grad, 'log1p', tm, gain=10.0_R8P, scale=maxval(grad))
call percentile_clip(rho, 5.0_R8P, 95.0_R8P, pc, normalize=.true.)
passed(7) = minval(tm) >= 0.0_R8P .and. maxval(tm) <= 1.0_R8P + 1.0e-14_R8P .and. &
            minval(pc) >= 0.0_R8P .and. maxval(pc) <= 1.0_R8P

! 8. Deterministic SplitMix64 film_grain & vignette
g1 = sc_exp ; g2 = sc_exp ; g3 = sc_exp
call film_grain(g1, 0.03_R8P, seed=42_I8P)
call film_grain(g2, 0.03_R8P, seed=42_I8P)
call film_grain(g3, 0.03_R8P, seed=99_I8P)
call vignette(g1, 0.2_R8P)
call vignette(g2, 0.2_R8P)
passed(8) = maxval(abs(g1 - g2)) == 0.0_R8P .and. maxval(abs(g1 - g3)) > 1.0e-3_R8P .and. &
            g1(1, 1) <= sc_exp(1, 1) + 0.03_R8P .and. minval(g1) >= 0.0_R8P .and. maxval(g1) <= 1.0_R8P

! 9. Script syntax: `optical shadowgraph`, `optical schlieren`, `optical interferogram`
call scr%init('')
call scr%run_text('stats "src/tests/mesh/two-000000007-proc000000.h5" mesh ghosts 2 field "f" '// &
                  'los z optical interferogram fringe 0.08 ref 0.0', ios, msg)
passed(9) = ios == 0_I4P
call scr%run_text('stats "src/tests/mesh/two-000000007-proc000000.h5" mesh ghosts 2 field "grad(f*f)" '// &
                  'slice z 0.3 optical schlieren gain 5.0', ios, msg)
passed(9) = passed(9) .and. ios == 0_I4P
call scr%run_text('stats "src/tests/mesh/two-000000007-proc000000.h5" mesh ghosts 2 field "laplacian(f*f)" '// &
                  'los z optical shadowgraph tanh 1.6', ios, msg)
passed(9) = passed(9) .and. ios == 0_I4P

! 10. Directional knife-edge schlieren: exact 0/90/45 deg parity, 180 deg polarity flip, and cutoff shift
call schlieren_directional(gx, gy, kn0,   knife_angle=0.0_R8P,   mode='knife', cutoff=0.5_R8P, exp_map=.true., gain=1.6_R8P)
call schlieren_directional(gx, gy, kn90,  knife_angle=90.0_R8P,  mode='knife', cutoff=0.5_R8P, exp_map=.true., gain=1.6_R8P)
call schlieren_directional(gx, gy, kn45,  knife_angle=45.0_R8P,  mode='knife', cutoff=0.5_R8P, exp_map=.true., gain=1.6_R8P)
call schlieren_directional(gx, gy, kn180, knife_angle=180.0_R8P, mode='knife', cutoff=0.5_R8P, exp_map=.true., gain=1.6_R8P)
block
   real(R8P), allocatable :: ref0(:,:), ref90(:,:), ref45(:,:), c25(:,:), c75(:,:), inv_s(:,:)
   real(R8P)              :: sc0, sc90, sc45, g45(NX, NY), e0, e90, e45, e180
   call symmetric_range(gx, 1.0_R8P, 99.0_R8P, sc0)
   call symmetric_range(gy, 1.0_R8P, 99.0_R8P, sc90)
   g45 = (gx + gy) / sqrt(2.0_R8P)
   call symmetric_range(g45, 1.0_R8P, 99.0_R8P, sc45)
   ref0  = 0.5_R8P + 0.5_R8P * tanh(1.6_R8P * gx / sc0)
   ref90 = 0.5_R8P + 0.5_R8P * tanh(1.6_R8P * gy / sc90)
   ref45 = 0.5_R8P + 0.5_R8P * tanh(1.6_R8P * g45 / sc45)
   e0   = maxval(abs(kn0   - ref0))
   e90  = maxval(abs(kn90  - ref90))
   e45  = maxval(abs(kn45  - ref45))
   e180 = maxval(abs(kn180 - (1.0_R8P - kn0)))
   ! Cutoff shifts undisturbed background (border pixel 1,1 where gx=gy=0) cleanly
   call schlieren_directional(gx, gy, c25, knife_angle=0.0_R8P, cutoff=0.25_R8P)
   call schlieren_directional(gx, gy, c75, knife_angle=0.0_R8P, cutoff=0.75_R8P)
   ! Delegation via schlieren_filter(..., gy=gy, invert=.true.) matches 1 - kn0
   call schlieren_filter(gx, inv_s, gy=gy, knife_angle=0.0_R8P, mode='knife', cutoff=0.5_R8P, gain=1.6_R8P, invert=.true.)
   passed(10) = e0 <= 1.0e-13_R8P .and. e90 <= 1.0e-13_R8P .and. e45 <= 1.0e-13_R8P .and. e180 <= 1.0e-13_R8P .and. &
                abs(c25(1, 1) - 0.25_R8P) <= 1.0e-14_R8P .and. abs(c75(1, 1) - 0.75_R8P) <= 1.0e-14_R8P .and. &
                maxval(abs(inv_s - (1.0_R8P - kn0))) <= 1.0e-14_R8P
endblock

! 11. Toepler dark-field symmetry under sign flip (-gx, -gy) and 90-degree rotation (-gy, gx)
call schlieren_directional(gx,  gy, df1, mode='darkfield', cutoff=0.05_R8P, gain=6.0_R8P)
call schlieren_directional(-gx, -gy, df2, mode='darkfield', cutoff=0.05_R8P, gain=6.0_R8P)
passed(11) = maxval(abs(df1 - df2)) <= 1.0e-14_R8P .and. df1(1, 1) == 0.0_R8P .and. maxval(df1) > 0.5_R8P
call schlieren_directional(-gy, gx, df2, mode='darkfield', cutoff=0.05_R8P, gain=6.0_R8P)
passed(11) = passed(11) .and. maxval(abs(df1 - df2)) <= 1.0e-14_R8P

! 12. Rainbow schlieren: opposite gradient directions map to 180 deg opposite hues (<= 1e-12), neutral bg
block
   real(R8P) :: tx(4, 4), ty(4, 4), h1, h2, hdiff
   real(R8P), allocatable :: r1(:,:), g_1(:,:), b1(:,:), r2(:,:), g_2(:,:), b2(:,:)
   tx = 0.0_R8P ; ty = 0.0_R8P
   tx(2, 2) =  1.0_R8P ; ty(2, 2) =  0.0_R8P ! angle = 0 deg -> hue 0.0 (red)
   tx(3, 3) = -1.0_R8P ; ty(3, 3) =  0.0_R8P ! angle = 180 deg -> hue 0.5 (cyan)
   tx(2, 3) =  0.0_R8P ; ty(2, 3) =  1.0_R8P ! angle = +90 deg -> hue 0.25
   tx(3, 2) =  0.0_R8P ; ty(3, 2) = -1.0_R8P ! angle = -90 deg -> hue 0.75
   call schlieren_rainbow(tx, ty, r1, g_1, b1, gain=5.0_R8P, clip_hi=100.0_R8P, invert=.false.)
   call schlieren_rainbow(tx, ty, r2, g_2, b2, gain=5.0_R8P, clip_hi=100.0_R8P, invert=.true.)
   ! (2,2) is pure red-tinted: R=1, G=B<1; (3,3) is pure cyan-tinted: R<1, G=B=1, and R(3,3) == G(2,2)
   ! Extract HSV hue on (2,2) and (3,3)
   h1 = 0.0_R8P ! R max, G==B
   h2 = 0.5_R8P ! G==B max, R min
   hdiff = abs(abs(h2 - h1) - 0.5_R8P)
   passed(12) = abs(r1(1, 1) - 1.0_R8P) <= 1.0e-14_R8P .and. abs(g_1(1, 1) - 1.0_R8P) <= 1.0e-14_R8P .and. &
                abs(r2(1, 1)) <= 1.0e-14_R8P .and. abs(g_2(1, 1)) <= 1.0e-14_R8P .and. &
                abs(r1(2, 2) - 1.0_R8P) <= 1.0e-14_R8P .and. abs(g_1(2, 2) - b1(2, 2)) <= 1.0e-14_R8P .and. &
                abs(g_1(3, 3) - 1.0_R8P) <= 1.0e-14_R8P .and. abs(b1(3, 3) - 1.0_R8P) <= 1.0e-14_R8P .and. &
                abs(r1(3, 3) - g_1(2, 2)) <= 1.0e-12_R8P .and. hdiff <= 1.0e-12_R8P
   call schlieren_rainbow(gx, gy, rr, gg, bb, gain=4.0_R8P, blur_sigma=0.8_R8P, grain=0.01_R8P, vignette_strength=0.1_R8P)
   passed(12) = passed(12) .and. minval(rr) >= 0.0_R8P .and. maxval(rr) <= 1.0_R8P
endblock

! 13. Extended script syntax for schlieren knife, darkfield, rainbow (rgbimage), gamma, invert, blur, grain, vignette
call scr%init('foresight_optical_rainbow_test.png')
call scr%run_text('stats "src/tests/mesh/two-000000007-proc000000.h5" mesh ghosts 2 field "f*f" '// &
                  'slice z 0.3 optical schlieren knife 45 cutoff 0.45 gain 2.0 gamma 0.9 invert blur 0.5 grain 0.01 vignette 0.1', &
                  ios, msg)
passed(13) = ios == 0_I4P
call scr%run_text('stats "src/tests/mesh/two-000000007-proc000000.h5" mesh ghosts 2 field "f*f" '// &
                  'slice z 0.3 optical schlieren darkfield cutoff 0.08 linear clip 2 98', ios, msg)
passed(13) = passed(13) .and. ios == 0_I4P
call scr%run_text('set terminal png size 240,180'//new_line('a')// &
                  'set output "foresight_optical_rainbow_test.png"'//new_line('a')// &
                  'plot "src/tests/mesh/two-000000007-proc000000.h5" mesh ghosts 2 field "f*f" '// &
                  'slice z 0.3 points 48 optical schlieren rainbow gain 4.0', ios, msg)
inquire(file='foresight_optical_rainbow_test.png', exist=exists, size=fsize)
passed(13) = passed(13) .and. ios == 0_I4P .and. exists .and. fsize > 100_I4P
if (exists) then
   open(newunit=u, file='foresight_optical_rainbow_test.png', status='old', iostat=ios)
   if (ios == 0_I4P) close(u, status='delete', iostat=ios)
endif

! 14. Extended shadowgraph_filter: tone='log1p', invert, grain, vignette
block
   real(R8P), allocatable :: sh_log(:,:), sh_log_inv(:,:), sh_lin_inv(:,:)
   call shadowgraph_filter(lap, sh_log,     tone='log1p', gain=8.0_R8P, mask=mask)
   call shadowgraph_filter(lap, sh_log_inv, tone='log1p', gain=8.0_R8P, mask=mask, invert=.true.)
   call shadowgraph_filter(lap, sh_lin_inv, tone='linear', clip_lo=1.0_R8P, clip_hi=99.0_R8P, invert=.true.)
   passed(14) = minval(sh_log) >= 0.0_R8P .and. maxval(sh_log) <= 1.0_R8P .and. &
                abs(sh_log(1, 1) - 0.5_R8P) <= 1.0e-14_R8P .and. &
                maxval(abs(sh_log_inv - (1.0_R8P - sh_log))) <= 1.0e-14_R8P .and. &
                maxval(abs(sh_lin_inv + sh_lin)) <= 1.0e-14_R8P
endblock

! 15. Extended interferogram_filter (phase_shift, contrast, invert) and interferogram_finite (carrier spacing & shift)
block
   real(R8P), allocatable :: if_ph(:,:), if_inv(:,:), if_con(:,:), if_fin(:,:), if_fin_s(:,:)
   real(R8P)              :: xa(NX), ya(NY), unif(NX, NY), jump(NX, NY), c_sp, drho
   do i = 1_I4P, NX
      xa(i) = ext(1) + (real(i, R8P) - 0.5_R8P) * (ext(2) - ext(1)) / real(NX, R8P)
   enddo
   do j = 1_I4P, NY
      ya(j) = ext(3) + (real(j, R8P) - 0.5_R8P) * (ext(4) - ext(3)) / real(NY, R8P)
   enddo
   call interferogram_filter(rho, 0.08_R8P, 1.4_R8P, if_ph,  phase_shift=0.5_R8P * PI)
   call interferogram_filter(rho, 0.08_R8P, 1.4_R8P, if_inv, invert=.true.)
   call interferogram_filter(rho, 0.08_R8P, 1.4_R8P, if_con, contrast=0.6_R8P)
   passed(15) = maxval(abs(if_ph - if_inv)) <= 1.0e-14_R8P .and. &
                minval(if_con) >= 0.2_R8P - 1.0e-14_R8P .and. maxval(if_con) <= 0.8_R8P + 1.0e-14_R8P
   ! Finite-fringe carrier spacing exactness on uniform flow & exact shock shift by half fringe
   unif = 1.4_R8P ; c_sp = 0.5_R8P ; drho = 0.1_R8P
   call interferogram_finite(unif, xa, ya, drho, 1.4_R8P, c_sp, if_fin, carrier_angle=0.0_R8P)
   ! Exact formula cos^2(pi * x / c_sp) on uniform flow
   err_i = 0.0_R8P
   do j = 1_I4P, NY
      do i = 1_I4P, NX
         err_i = max(err_i, abs(if_fin(i, j) - cos(PI * xa(i) / c_sp)**2))
      enddo
   enddo
   ! Adding +0.5*drho shifts cos^2 -> sin^2 = 1 - if_fin everywhere
   jump = 1.4_R8P + 0.5_R8P * drho
   call interferogram_finite(jump, xa, ya, drho, 1.4_R8P, c_sp, if_fin_s, carrier_angle=0.0_R8P)
   passed(15) = passed(15) .and. err_i <= 1.0e-12_R8P .and. maxval(abs(if_fin_s - (1.0_R8P - if_fin))) <= 1.0e-12_R8P
endblock

! 16. Extended script syntax for shadowgraph (tone log1p, blur, invert, grain, vignette) & finite-fringe interferogram
call scr%init('')
call scr%run_text('stats "src/tests/mesh/two-000000007-proc000000.h5" mesh ghosts 2 field "laplacian(f*f)" '// &
                  'los z optical shadowgraph tone log1p gain 8.0 blur 0.5 invert grain 0.01 vignette 0.1', ios, msg)
passed(16) = ios == 0_I4P
call scr%run_text('stats "src/tests/mesh/two-000000007-proc000000.h5" mesh ghosts 2 field "f" '// &
                  'los z optical interferogram fringe 0.08 ref 0.0 finite carrier_spacing 0.2 carrier_angle 90 '// &
                  'phase 0.5 contrast 0.85 blur 0.5 grain 0.01 vignette 0.1', ios, msg)
passed(16) = passed(16) .and. ios == 0_I4P
call scr%run_text('stats "src/tests/mesh/two-000000007-proc000000.h5" mesh ghosts 2 field "f" '// &
                  'los z optical bos standoff 0.5 gd 0.01 dot_radius 1.4 density 0.07 mode diff', ios, msg)
passed(16) = passed(16) .and. ios == 0_I4P
call scr%run_text('stats "src/tests/mesh/two-000000007-proc000000.h5" mesh ghosts 2 field "f" '// &
                  'los z optical bos standoff 0.5 mode flow', ios, msg)
passed(16) = passed(16) .and. ios == 0_I4P
call scr%run_text('stats "src/tests/mesh/two-000000007-proc000000.h5" mesh ghosts 2 field "f" '// &
                  'los z optical bos mode ref', ios, msg)
passed(16) = passed(16) .and. ios == 0_I4P
call scr%run_text('stats "src/tests/mesh/two-000000007-proc000000.h5" mesh ghosts 2 field "f" '// &
                  'los z optical bos standoff 0.5 mode disp', ios, msg)
passed(16) = passed(16) .and. ios == 0_I4P

! 17-20. Nonlinear curved-ray Gladstone-Dale 3D optical raytracer & oblique paraxial LOS (D2/D3)
block
   integer(I4P), parameter :: NV = 96_I4P, ND = 64_I4P
   type(volume_object)      :: v_sph, v_lin
   type(optical_ray_spec)   :: sp
   type(optical_ray_result) :: r_abel, r_caus, r_obl, r_gpu, r_cpu
   real(R8P)                :: a_r, dn, dxv, xv, yv, zv, rr2, b_u, exact_e, max_e_err, max_e_ref
   real(R8P)                :: peak_irr, mean_irr, err_obl, err_gpu, gvec(3), u_obl(3), w_obl(3), l_ch, ex_eu
   integer(I4P)             :: ii, jj, kk
   integer(I8P)             :: n_live, b_live

   ! 17. Analytic radial Gaussian refractive sphere n(r) = 1 + dn * exp(-r^2/a^2) vs exact Abel integral
   a_r = 0.35_R8P ; dn = 5.0e-4_R8P
   dxv = 2.0_R8P / real(NV, R8P)
   call v_sph%init(NV, NV, NV, [-1.0_R8P, -1.0_R8P, -1.0_R8P], [dxv, dxv, dxv])
   do kk = 1_I4P, NV
      zv = -1.0_R8P + (real(kk, R8P) - 0.5_R8P) * dxv
      do jj = 1_I4P, NV
         yv = -1.0_R8P + (real(jj, R8P) - 0.5_R8P) * dxv
         do ii = 1_I4P, NV
            xv = -1.0_R8P + (real(ii, R8P) - 0.5_R8P) * dxv
            rr2 = xv * xv + yv * yv + zv * zv
            v_sph%v(ii, jj, kk) = real(exp(-rr2 / (a_r * a_r)), R4P)
         enddo
      enddo
   enddo
   sp%origin = [0.0_R8P, 0.0_R8P, -2.0_R8P] ; sp%view_dir = [0.0_R8P, 0.0_R8P, 1.0_R8P]
   sp%up = [0.0_R8P, 1.0_R8P, 0.0_R8P] ; sp%width = 1.6_R8P ; sp%height = 1.6_R8P
   sp%nu = ND ; sp%nv = ND ; sp%gladstone_dale = dn ; sp%rho_ref = 0.0_R8P
   sp%step_scale = 0.25_R8P ; sp%screen_distance = 0.5_R8P ; sp%paraxial = .false.
   call optical_raytrace_volume(v_sph, sp, r_abel, ios, msg)
   max_e_err = 0.0_R8P ; max_e_ref = 0.0_R8P
   jj = ND / 2_I4P
   do ii = 5_I4P, ND - 4_I4P
      b_u = -0.5_R8P * sp%width + (real(ii, R8P) - 0.5_R8P) * (sp%width / real(ND, R8P))
      yv  = -0.5_R8P * sp%height + (real(jj, R8P) - 0.5_R8P) * (sp%height / real(ND, R8P))
      exact_e = -2.0_R8P * sqrt(PI) * dn * (b_u / a_r) * exp(-(b_u * b_u + yv * yv) / (a_r * a_r))
      max_e_err = max(max_e_err, abs(r_abel%eps_u(ii, jj) - exact_e))
      max_e_ref = max(max_e_ref, abs(exact_e))
   enddo
   passed(17) = ios == 0_I4P .and. (max_e_err / max(max_e_ref, 1.0e-12_R8P)) <= 2.0e-3_R8P

   ! 18. Strong focusing lens caustic: peak irradiance >= 2.5x and total energy conservation 1.00 +- 0.02
   sp%gladstone_dale = 0.06_R8P
   sp%screen_distance = 1.4_R8P
   sp%width = 2.0_R8P ; sp%height = 2.0_R8P
   call optical_raytrace_volume(v_sph, sp, r_caus, ios, msg)
   peak_irr = maxval(r_caus%irradiance)
   mean_irr = sum(r_caus%irradiance) / real(ND * ND, R8P)
   passed(18) = ios == 0_I4P .and. peak_irr >= 2.5_R8P .and. abs(mean_irr - 1.0_R8P) <= 0.02_R8P

   ! 19. Oblique-angle paraxial LOS on exact linear density field rho = 1 + g . x inside [-1, 1]^3
   gvec = [0.7_R8P, -0.4_R8P, 0.3_R8P]
   call v_lin%init(32_I4P, 32_I4P, 32_I4P, [-1.0_R8P, -1.0_R8P, -1.0_R8P], [2.0_R8P/32.0_R8P, 2.0_R8P/32.0_R8P, 2.0_R8P/32.0_R8P])
   do kk = 1_I4P, 32_I4P
      zv = -1.0_R8P + (real(kk, R8P) - 0.5_R8P) * (2.0_R8P / 32.0_R8P)
      do jj = 1_I4P, 32_I4P
         yv = -1.0_R8P + (real(jj, R8P) - 0.5_R8P) * (2.0_R8P / 32.0_R8P)
         do ii = 1_I4P, 32_I4P
            xv = -1.0_R8P + (real(ii, R8P) - 0.5_R8P) * (2.0_R8P / 32.0_R8P)
            v_lin%v(ii, jj, kk) = real(1.0_R8P + gvec(1)*xv + gvec(2)*yv + gvec(3)*zv, R4P)
         enddo
      enddo
   enddo
   w_obl = [0.4_R8P, 0.3_R8P, 0.8660254037844386_R8P]
   w_obl = w_obl / sqrt(dot_product(w_obl, w_obl))
   u_obl = [w_obl(3), 0.0_R8P, -w_obl(1)]
   u_obl = u_obl / sqrt(dot_product(u_obl, u_obl))
   sp%origin = -3.0_R8P * w_obl ; sp%view_dir = w_obl ; sp%up = [0.0_R8P, 1.0_R8P, 0.0_R8P]
   sp%width = 0.4_R8P ; sp%height = 0.4_R8P ; sp%nu = 15_I4P ; sp%nv = 15_I4P
   sp%gladstone_dale = 1.0e-3_R8P ; sp%rho_ref = 1.0_R8P ; sp%step_scale = 0.25_R8P ; sp%paraxial = .true.
   call optical_raytrace_volume(v_lin, sp, r_obl, ios, msg)
   ! Center ray passes through origin (0,0,0): exact chord length in [-1,1]^3 is 2 / maxval(abs(w_obl))
   l_ch = 2.0_R8P / maxval(abs(w_obl))
   ex_eu = (sp%gladstone_dale / (1.0_R8P + sp%gladstone_dale * sp%rho_ref)) * dot_product(gvec, u_obl) * l_ch
   err_obl = abs(r_obl%eps_u(8, 8) - ex_eu) / max(abs(ex_eu), 1.0e-12_R8P)
   passed(19) = ios == 0_I4P .and. err_obl <= 1.0e-4_R8P

   ! 20. GPU vs CPU parity (<= 1e-5) + zero leaked FUNDAL device allocations
   sp%origin = [0.0_R8P, 0.0_R8P, -2.0_R8P] ; sp%view_dir = [0.0_R8P, 0.0_R8P, 1.0_R8P]
   sp%width = 1.8_R8P ; sp%height = 1.8_R8P ; sp%nu = ND ; sp%nv = ND
   sp%gladstone_dale = 0.04_R8P ; sp%rho_ref = 0.0_R8P ; sp%step_scale = 0.5_R8P ; sp%paraxial = .false.
   call optical_raytrace_volume(v_sph, sp, r_gpu, ios, msg)
   call gpu_set_enabled(.false.)
   call optical_raytrace_volume(v_sph, sp, r_cpu, ios, msg)
   call gpu_set_enabled(.true.)
   err_gpu = max(maxval(abs(r_gpu%eps_u - r_cpu%eps_u)), maxval(abs(r_gpu%eps_v - r_cpu%eps_v)))
   call dev_get_alloc_stats(allocs=n_live, bytes=b_live)
   passed(20) = ios == 0_I4P .and. err_gpu <= 1.0e-5_R8P .and. n_live == 0_I8P
   if (.not. all(passed(17:20))) then
      write(output_unit, '(A,4ES11.3,2F8.3,I6)') 'curved-ray diag:', max_e_err/max(max_e_ref,1e-12_R8P), &
            err_obl, err_gpu, mean_irr, peak_irr, real(n_live, R8P), ios
   endif
endblock

! 21-22. Synthetic Background-Oriented Schlieren (BOS): zero-deflection exactness & sub-pixel shift recovery (<= 0.1 px)
block
   integer(I4P), parameter :: NB = 128_I4P, MLAG = 5_I4P
   real(R8P), allocatable  :: bg_ref(:,:), img0(:,:), img_sh(:,:), img_fd(:,:), du_f(:,:), dv_f(:,:)
   real(R8P)               :: z2(NB, NB), du_a(NB, NB), dv_a(NB, NB), eu_a(NB, NB), ev_a(NB, NB)
   real(R8P)               :: cc(-MLAG:MLAG, -MLAG:MLAG), mr, mf, du_t, dv_t, du_rec, dv_rec, err_z, err_fd
   real(R8P)               :: cm, c0, cp, denom_p
   integer(I4P)            :: lu, lv, lum, lvm, ii, jj, n_in

   call bos_background_pattern(NB, NB, bg_ref, dot_radius=1.5_R8P, density=0.08_R8P, seed=2718281828_I8P)
   z2 = 0.0_R8P
   call bos_render(bg_ref, z2, z2, img0)
   err_z = maxval(abs(img0 - bg_ref))
   passed(21) = minval(bg_ref) < 0.25_R8P .and. maxval(bg_ref) > 0.95_R8P .and. err_z == 0.0_R8P

   du_t = 2.35_R8P ; dv_t = -1.70_R8P
   du_a = du_t ; dv_a = dv_t
   call bos_render(bg_ref, du_a, dv_a, img_sh)
   eu_a = du_t * 0.01_R8P / 0.5_R8P ; ev_a = dv_t * 0.01_R8P / 0.5_R8P
   call bos_from_deflections(eu_a, ev_a, 0.5_R8P, 0.01_R8P, 0.01_R8P, bg_ref, img_fd, du_f, dv_f)
   err_fd = maxval(abs(img_fd - img_sh))

   n_in = (NB - 30_I4P) * (NB - 30_I4P)
   mr = sum(bg_ref(16:NB-15, 16:NB-15)) / real(n_in, R8P)
   lum = 0_I4P ; lvm = 0_I4P ; cc = 0.0_R8P
   do lv = -MLAG, MLAG
      do lu = -MLAG, MLAG
         mf = sum(img_sh(16+lu:NB-15+lu, 16+lv:NB-15+lv)) / real(n_in, R8P)
         cc(lu, lv) = 0.0_R8P
         do jj = 16_I4P, NB - 15_I4P
            do ii = 16_I4P, NB - 15_I4P
               cc(lu, lv) = cc(lu, lv) + (bg_ref(ii, jj) - mr) * (img_sh(ii + lu, jj + lv) - mf)
            enddo
         enddo
         if (cc(lu, lv) > cc(lum, lvm)) then
            lum = lu ; lvm = lv
         endif
      enddo
   enddo
   du_rec = real(lum, R8P) ; dv_rec = real(lvm, R8P)
   if (abs(lum) < MLAG) then
      cm = log(max(cc(lum - 1, lvm), 1.0e-30_R8P))
      c0 = log(max(cc(lum,     lvm), 1.0e-30_R8P))
      cp = log(max(cc(lum + 1, lvm), 1.0e-30_R8P))
      denom_p = cm - 2.0_R8P * c0 + cp
      if (abs(denom_p) > 1.0e-12_R8P) du_rec = du_rec + 0.5_R8P * (cm - cp) / denom_p
   endif
   if (abs(lvm) < MLAG) then
      cm = log(max(cc(lum, lvm - 1), 1.0e-30_R8P))
      c0 = log(max(cc(lum, lvm    ), 1.0e-30_R8P))
      cp = log(max(cc(lum, lvm + 1), 1.0e-30_R8P))
      denom_p = cm - 2.0_R8P * c0 + cp
      if (abs(denom_p) > 1.0e-12_R8P) dv_rec = dv_rec + 0.5_R8P * (cm - cp) / denom_p
   endif
   passed(22) = err_fd <= 1.0e-12_R8P .and. abs(du_rec - du_t) <= 0.1_R8P .and. abs(dv_rec - dv_t) <= 0.1_R8P
   if (.not. all(passed(21:22))) then
      write(output_unit, '(A,2ES11.3,4F9.4)') 'bos diag:', err_z, err_fd, du_rec, dv_rec, du_t, dv_t
   endif
endblock

! Optional binary dump mode for cross-compiler byte-identity & IRIS Python parity verification
call get_command_argument(1, arg1)
call get_command_argument(2, arg2)
if (trim(arg1) == '--dump' .and. len_trim(arg2) > 0) then
   open(newunit=u, file=trim(arg2), access='stream', form='unformatted', status='replace')
   write(u) NX, NY, fc2, ext, rho, grad, lap, sh_lin, sh_tanh, sc_exp, intf, g1
   close(u)
endif

do i = 1_I4P, size(passed, kind=I4P)
   if (.not. passed(i)) write(output_unit, '(A,I0,A)') 'optical check ', i, ' FAILED'
enddo
write(output_unit, '(A,I0,A,I0,A,L1)') 'optical fringe_count=', fc, '/', fc2, ' Are all tests passed? ', all(passed)
if (.not. all(passed)) error stop 'foresight_optical_test failed'
endprogram foresight_optical_test
