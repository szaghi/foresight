!< foresight_optical_test: verify shadowgraph, schlieren, interferogram, fringe_count, and composable 2D image filters,
!< plus optional binary dump mode (`--dump FILE`) for cross-compiler byte-identity and IRIS Python parity checks.
program foresight_optical_test
use, intrinsic :: iso_fortran_env, only : output_unit
use foresight, only : body_mask, crop_image, crop_plane, film_grain, fringe_count, gaussian_blur, &
                      interferogram_filter, mesh_plane, optical_percentile, percentile_clip, schlieren_filter, &
                      script_object, shadowgraph_filter, symmetric_range, tone_map, vignette, I4P, I8P, R8P

implicit none
integer(I4P), parameter       :: NX = 96_I4P, NY = 64_I4P
real(R8P), parameter          :: PI = acos(-1.0_R8P)
real(R8P)                     :: rho(NX, NY), grad(NX, NY), lap(NX, NY), ext(4), poly(2, 3)
logical                       :: mask(NX, NY)
real(R8P), allocatable        :: sh_lin(:,:), sh_tanh(:,:), sc_exp(:,:), sc_lin(:,:), intf(:,:), cropped(:,:)
real(R8P), allocatable        :: g1(:,:), g2(:,:), g3(:,:), bl(:,:), tm(:,:), pc(:,:)
real(R8P)                     :: x, y, r2, vmin, vmax, cext(4), p99, err_i, err_s, err_c, s_in, s_out
integer(I4P)                  :: i, j, fc, fc2, ios, u
character(len=256)            :: arg1, arg2
character(len=:), allocatable :: msg
type(mesh_plane)              :: pl, pl_crop
type(script_object)           :: scr
logical                       :: passed(9)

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
! Central-difference gradient magnitude & Laplacian on interior (0 at 1-cell border)
grad = 0.0_R8P ; lap = 0.0_R8P
do j = 2_I4P, NY - 1_I4P
   do i = 2_I4P, NX - 1_I4P
      block
         real(R8P) :: hx, hy, rx, ry
         hx = (ext(2) - ext(1)) / real(NX, R8P)
         hy = (ext(4) - ext(3)) / real(NY, R8P)
         rx = (rho(i + 1, j) - rho(i - 1, j)) / (2.0_R8P * hx)
         ry = (rho(i, j + 1) - rho(i, j - 1)) / (2.0_R8P * hy)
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
