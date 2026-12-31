!< foresight_volume_render_kernels, FUNDAL GPU-offloaded FP32 direct volume raycasting kernel.

#include "fundal.H"

module foresight_volume_render_kernels
!< foresight_volume_render_kernels, FUNDAL GPU-offloaded FP32 direct volume raycasting kernel.
!<
!< Implements the direct front-to-back volume raycaster as a module-level `*_dev` kernel over explicit-shape FUNDAL
!< device arrays (never pointer dummies, per `szaghi/FUNDAL#13`), with paired OpenACC (`DEV_OAC`) and OpenMP target
!< (`DEV_OMP`) directives and compile-time CPU fallback:
!< - Strictly FP32 (`R4P`) throughout the inner ray-marching loop (avoiding the 1:64 consumer-GPU FP64 ALU bottleneck).
!< - 8x8x8 brick max-value empty-space skipping with slab exit jump.
!< - Exact opaque Z-buffer termination (`t_op = zbuf(px, py) / cos_th`).
!< - Deterministic 64-bit SplitMix per-pixel ray start jitter (bit-identical across runs).
!< - Camera-azimuth wedge cutaway (optionally gated by `bow_dev`) and two-sided central-difference Blinn-Phong shading.
use penf, only : I1P, I4P, I8P, R4P

implicit none
private
public :: raycast_volume_composite_dev

integer(I4P), parameter :: BRICK_SIZE = 8_I4P
real(R4P),    parameter :: Z_INF      = 1.0e30_R4P

contains
   subroutine raycast_volume_composite_dev(nx, ny, nz, nu_x, nu_y, nu_z, nv_x, nv_y, nv_z, &
                                           nbx, nby, nbz, nbow_x, nbow_y, nbow_z, w, h, &
                                           u8_dev, v32_dev, brick_max_dev, bow_dev, lut_rgb_dev, lut_sigma_dev, &
                                           rgb_dev, zbuf_dev, &
                                           use_fp32_i, v_min, v_inv_span, &
                                           vlo1, vlo2, vlo3, vhi1, vhi2, vhi3, &
                                           vsp1, vsp2, vsp3, inv_sp1, inv_sp2, inv_sp3, &
                                           bsw1, bsw2, bsw3, min_vis, step_w, &
                                           cpos1, cpos2, cpos3, cr1, cr2, cr3, cu1, cu2, cu3, cf1, cf2, cf3, &
                                           zn, hw, hh, inv_fy, inv_so, is_ortho_i, &
                                           lkey1, lkey2, lkey3, do_shade_i, do_jit_i, do_cut_i, cut_bow_i, &
                                           cut_a1, cut_a2, cam_az1, cam_az2, cos_cut, &
                                           ambient, diffuse, specular, shininess)
   !< FUNDAL device kernel: march all `w x h` camera rays in FP32 (8-bit `u8_dev` or direct FP32 `v32_dev`) and
   !< composite front-to-back over `(rgb_dev, zbuf_dev)`.
   integer(I4P), intent(in)    :: nx, ny, nz, nu_x, nu_y, nu_z, nv_x, nv_y, nv_z
   integer(I4P), intent(in)    :: nbx, nby, nbz, nbow_x, nbow_y, nbow_z, w, h
   integer(I1P), intent(in)    :: u8_dev(nu_x, nu_y, nu_z)
   real(R4P),    intent(in)    :: v32_dev(nv_x, nv_y, nv_z)
   integer(I4P), intent(in)    :: brick_max_dev(nbx, nby, nbz)
   integer(I1P), intent(in)    :: bow_dev(nbow_x, nbow_y, nbow_z)
   real(R4P),    intent(in)    :: lut_rgb_dev(3, 256)
   real(R4P),    intent(in)    :: lut_sigma_dev(256)
   real(R4P),    intent(inout) :: rgb_dev(3, w, h)
   real(R4P),    intent(in)    :: zbuf_dev(w, h)
   integer(I4P), intent(in)    :: use_fp32_i
   real(R4P),    intent(in)    :: v_min, v_inv_span
   real(R4P),    intent(in)    :: vlo1, vlo2, vlo3, vhi1, vhi2, vhi3
   real(R4P),    intent(in)    :: vsp1, vsp2, vsp3, inv_sp1, inv_sp2, inv_sp3
   real(R4P),    intent(in)    :: bsw1, bsw2, bsw3, step_w
   integer(I4P), intent(in)    :: min_vis
   real(R4P),    intent(in)    :: cpos1, cpos2, cpos3, cr1, cr2, cr3, cu1, cu2, cu3, cf1, cf2, cf3
   real(R4P),    intent(in)    :: zn, hw, hh, inv_fy, inv_so
   integer(I4P), intent(in)    :: is_ortho_i, do_shade_i, do_jit_i, do_cut_i, cut_bow_i, cut_a1, cut_a2
   real(R4P),    intent(in)    :: lkey1, lkey2, lkey3, cam_az1, cam_az2, cos_cut
   real(R4P),    intent(in)    :: ambient, diffuse, specular, shininess

   integer(I4P) :: px, py, i0, j0, k0, i1, j1, k1, bx, by, bz, lut_i, lut_i1, nsteps, st
   integer(I4P) :: ic, jc, kc, im, ip, jm, jp, km, kp, hval
   integer(I8P) :: h64
   real(R4P)    :: sx, sy, ro1, ro2, ro3, rd1, rd2, rd3, ird1, ird2, ird3, cos_th, t_op
   real(R4P)    :: t0x, t1x, t0y, t1y, t0z, t1z, tmin, tmax, t_st, t_ed, t, t_next, dt, t_skip
   real(R4P)    :: acc_r, acc_g, acc_b, acc_a, one_ma, p1, p2, p3, fx, fy, fz, tx, ty, tz
   real(R4P)    :: s000, s100, s010, s110, s001, s101, s011, s111, sval, u_lut, tf_w, sig, alpha_s
   real(R4P)    :: cr_s, cg_s, cb_s, gx, gy, gz, g2, inv_g, ndl, hv1, hv2, hv3, inv_h, ndh
   real(R4P)    :: shade_f, spec_f, jit_f, u_c, v_c, r_uv, b_ex_x, b_ex_y, b_ex_z
   real(R4P)    :: blo1, blo2, blo3, bhi1, bhi2, bhi3

   !$acc parallel loop independent gang vector collapse(2) &
   !$acc DEVICEVAR(u8_dev, v32_dev, brick_max_dev, bow_dev, lut_rgb_dev, lut_sigma_dev, rgb_dev, zbuf_dev)
   !$omp OMPLOOP collapse(2) &
   !$omp private(i0, j0, k0, i1, j1, k1, bx, by, bz, lut_i, lut_i1, nsteps, st, &
   !$omp         ic, jc, kc, im, ip, jm, jp, km, kp, hval, h64, &
   !$omp         sx, sy, ro1, ro2, ro3, rd1, rd2, rd3, ird1, ird2, ird3, cos_th, t_op, &
   !$omp         t0x, t1x, t0y, t1y, t0z, t1z, tmin, tmax, t_st, t_ed, t, t_next, dt, t_skip, &
   !$omp         acc_r, acc_g, acc_b, acc_a, one_ma, p1, p2, p3, fx, fy, fz, tx, ty, tz, &
   !$omp         s000, s100, s010, s110, s001, s101, s011, s111, sval, u_lut, tf_w, sig, alpha_s, &
   !$omp         cr_s, cg_s, cb_s, gx, gy, gz, g2, inv_g, ndl, hv1, hv2, hv3, inv_h, ndh, &
   !$omp         shade_f, spec_f, jit_f, u_c, v_c, r_uv, b_ex_x, b_ex_y, b_ex_z, &
   !$omp         blo1, blo2, blo3, bhi1, bhi2, bhi3) &
   !$omp DEVICEPTR(u8_dev, v32_dev, brick_max_dev, bow_dev, lut_rgb_dev, lut_sigma_dev, rgb_dev, zbuf_dev)
   do py = 1_I4P, h
      do px = 1_I4P, w
         sy = hh - (real(py, R4P) - 0.5_R4P)
         sx = (real(px, R4P) - 0.5_R4P) - hw
         if (is_ortho_i /= 0_I4P) then
            ro1 = cpos1 + (sx * inv_so) * cr1 + (sy * inv_so) * cu1
            ro2 = cpos2 + (sx * inv_so) * cr2 + (sy * inv_so) * cu2
            ro3 = cpos3 + (sx * inv_so) * cr3 + (sy * inv_so) * cu3
            rd1 = cf1 ; rd2 = cf2 ; rd3 = cf3
            cos_th = 1.0_R4P
         else
            ro1 = cpos1 ; ro2 = cpos2 ; ro3 = cpos3
            rd1 = (sx * inv_fy) * cr1 + (sy * inv_fy) * cu1 + cf1
            rd2 = (sx * inv_fy) * cr2 + (sy * inv_fy) * cu2 + cf2
            rd3 = (sx * inv_fy) * cr3 + (sy * inv_fy) * cu3 + cf3
            cos_th = 1.0_R4P / sqrt(rd1 * rd1 + rd2 * rd2 + rd3 * rd3)
            rd1 = rd1 * cos_th ; rd2 = rd2 * cos_th ; rd3 = rd3 * cos_th
         endif

         if (abs(rd1) > 1.0e-12_R4P) then
            ird1 = 1.0_R4P / rd1
            t0x = (vlo1 - ro1) * ird1 ; t1x = (vhi1 - ro1) * ird1
         else
            ird1 = 0.0_R4P
            if (ro1 < vlo1 .or. ro1 > vhi1) cycle
            t0x = -Z_INF ; t1x = Z_INF
         endif
         if (abs(rd2) > 1.0e-12_R4P) then
            ird2 = 1.0_R4P / rd2
            t0y = (vlo2 - ro2) * ird2 ; t1y = (vhi2 - ro2) * ird2
         else
            ird2 = 0.0_R4P
            if (ro2 < vlo2 .or. ro2 > vhi2) cycle
            t0y = -Z_INF ; t1y = Z_INF
         endif
         if (abs(rd3) > 1.0e-12_R4P) then
            ird3 = 1.0_R4P / rd3
            t0z = (vlo3 - ro3) * ird3 ; t1z = (vhi3 - ro3) * ird3
         else
            ird3 = 0.0_R4P
            if (ro3 < vlo3 .or. ro3 > vhi3) cycle
            t0z = -Z_INF ; t1z = Z_INF
         endif

         tmin = max(min(t0x, t1x), max(min(t0y, t1y), min(t0z, t1z)))
         tmax = min(max(t0x, t1x), min(max(t0y, t1y), max(t0z, t1z)))
         if (tmax <= tmin .or. tmax <= zn) cycle

         if (zbuf_dev(px, py) < Z_INF * 0.5_R4P) then
            t_op = zbuf_dev(px, py) / cos_th
         else
            t_op = Z_INF
         endif
         t_st = max(tmin, zn)
         t_ed = min(tmax, t_op)
         if (t_ed <= t_st + 1.0e-6_R4P) cycle

         acc_r = 0.0_R4P ; acc_g = 0.0_R4P ; acc_b = 0.0_R4P ; acc_a = 0.0_R4P

         if (do_jit_i /= 0_I4P) then
            h64 = ieor(int(px, I8P) * 73856093_I8P, int(py, I8P) * 19349663_I8P)
            h64 = ieor(h64, ishft(h64, -13_I4P))
            h64 = mod(abs(h64) * 2654435761_I8P, 2147483647_I8P)
            hval = int(iand(ieor(h64, ishft(h64, -11_I4P)), 65535_I8P), I4P)
            jit_f = (real(hval, R4P) + 0.5_R4P) / 65536.0_R4P
         else
            jit_f = 0.5_R4P
         endif

         t = t_st
         nsteps = int((t_ed - t_st) / step_w, I4P) + 4_I4P
         st = 0_I4P
         do while (t < t_ed .and. st < nsteps)
            st = st + 1_I4P
            if (st == 1_I4P) then
               t_next = min(t + jit_f * step_w, t_ed)
            else
               t_next = min(t + step_w, t_ed)
            endif
            dt = t_next - t
            if (dt <= 1.0e-7_R4P) exit

            p1 = ro1 + (t + 0.5_R4P * dt) * rd1
            p2 = ro2 + (t + 0.5_R4P * dt) * rd2
            p3 = ro3 + (t + 0.5_R4P * dt) * rd3
            fx = (p1 - vlo1) * inv_sp1
            fy = (p2 - vlo2) * inv_sp2
            fz = (p3 - vlo3) * inv_sp3

            bx = min(max(int(floor(fx), I4P) / BRICK_SIZE + 1_I4P, 1_I4P), nbx)
            by = min(max(int(floor(fy), I4P) / BRICK_SIZE + 1_I4P, 1_I4P), nby)
            bz = min(max(int(floor(fz), I4P) / BRICK_SIZE + 1_I4P, 1_I4P), nbz)
            if (brick_max_dev(bx, by, bz) < min_vis) then
               blo1 = vlo1 + real(bx - 1_I4P, R4P) * bsw1
               blo2 = vlo2 + real(by - 1_I4P, R4P) * bsw2
               blo3 = vlo3 + real(bz - 1_I4P, R4P) * bsw3
               bhi1 = blo1 + bsw1 ; bhi2 = blo2 + bsw2 ; bhi3 = blo3 + bsw3
               b_ex_x = merge((bhi1 - ro1) * ird1, (blo1 - ro1) * ird1, rd1 >= 0.0_R4P)
               b_ex_y = merge((bhi2 - ro2) * ird2, (blo2 - ro2) * ird2, rd2 >= 0.0_R4P)
               b_ex_z = merge((bhi3 - ro3) * ird3, (blo3 - ro3) * ird3, rd3 >= 0.0_R4P)
               if (abs(rd1) <= 1.0e-12_R4P) b_ex_x = Z_INF
               if (abs(rd2) <= 1.0e-12_R4P) b_ex_y = Z_INF
               if (abs(rd3) <= 1.0e-12_R4P) b_ex_z = Z_INF
               t_skip = min(b_ex_x, min(b_ex_y, b_ex_z))
               t = max(t_next, min(t_skip + 1.0e-4_R4P * step_w, t_ed))
               cycle
            endif

            if (do_cut_i /= 0_I4P) then
               if (cut_a1 == 1_I4P) then
                  u_c = p1
               elseif (cut_a1 == 2_I4P) then
                  u_c = p2
               else
                  u_c = p3
               endif
               if (cut_a2 == 1_I4P) then
                  v_c = p1
               elseif (cut_a2 == 2_I4P) then
                  v_c = p2
               else
                  v_c = p3
               endif
               r_uv = sqrt(u_c * u_c + v_c * v_c)
               if (r_uv > 1.0e-6_R4P .and. (u_c * cam_az1 + v_c * cam_az2) > r_uv * cos_cut) then
                  if (cut_bow_i == 0_I4P) then
                     t = t_next
                     cycle
                  else
                     ic = min(max(int(floor(fx), I4P) + 1_I4P, 1_I4P), nbow_x)
                     jc = min(max(int(floor(fy), I4P) + 1_I4P, 1_I4P), nbow_y)
                     kc = min(max(int(floor(fz), I4P) + 1_I4P, 1_I4P), nbow_z)
                     if (bow_dev(ic, jc, kc) /= 0_I1P) then
                        t = t_next
                        cycle
                     endif
                  endif
               endif
            endif

            fx = fx + 0.5_R4P ; fy = fy + 0.5_R4P ; fz = fz + 0.5_R4P
            i0 = min(max(int(floor(fx), I4P), 1_I4P), nx) ; i1 = min(i0 + 1_I4P, nx)
            tx = min(max(fx - real(i0, R4P), 0.0_R4P), 1.0_R4P)
            j0 = min(max(int(floor(fy), I4P), 1_I4P), ny) ; j1 = min(j0 + 1_I4P, ny)
            ty = min(max(fy - real(j0, R4P), 0.0_R4P), 1.0_R4P)
            k0 = min(max(int(floor(fz), I4P), 1_I4P), nz) ; k1 = min(k0 + 1_I4P, nz)
            tz = min(max(fz - real(k0, R4P), 0.0_R4P), 1.0_R4P)

            if (use_fp32_i /= 0_I4P) then
               s000 = v32_dev(i0, j0, k0) ; s100 = v32_dev(i1, j0, k0)
               s010 = v32_dev(i0, j1, k0) ; s110 = v32_dev(i1, j1, k0)
               s001 = v32_dev(i0, j0, k1) ; s101 = v32_dev(i1, j0, k1)
               s011 = v32_dev(i0, j1, k1) ; s111 = v32_dev(i1, j1, k1)
               sval = (1.0_R4P - tz) * ((1.0_R4P - ty) * ((1.0_R4P - tx) * s000 + tx * s100) + &
                                        ty             * ((1.0_R4P - tx) * s010 + tx * s110)) + &
                      tz             * ((1.0_R4P - ty) * ((1.0_R4P - tx) * s001 + tx * s101) + &
                                        ty             * ((1.0_R4P - tx) * s011 + tx * s111))
               u_lut = min(1.0_R4P, max(0.0_R4P, (sval - v_min) * v_inv_span)) * 255.0_R4P
               lut_i = min(254_I4P, max(0_I4P, int(floor(u_lut), I4P))) + 1_I4P
               lut_i1 = lut_i + 1_I4P
               tf_w = u_lut - real(lut_i - 1_I4P, R4P)
               sig = (1.0_R4P - tf_w) * lut_sigma_dev(lut_i) + tf_w * lut_sigma_dev(lut_i1)
            else
               s000 = real(iand(int(u8_dev(i0, j0, k0), I4P), 255_I4P), R4P)
               s100 = real(iand(int(u8_dev(i1, j0, k0), I4P), 255_I4P), R4P)
               s010 = real(iand(int(u8_dev(i0, j1, k0), I4P), 255_I4P), R4P)
               s110 = real(iand(int(u8_dev(i1, j1, k0), I4P), 255_I4P), R4P)
               s001 = real(iand(int(u8_dev(i0, j0, k1), I4P), 255_I4P), R4P)
               s101 = real(iand(int(u8_dev(i1, j0, k1), I4P), 255_I4P), R4P)
               s011 = real(iand(int(u8_dev(i0, j1, k1), I4P), 255_I4P), R4P)
               s111 = real(iand(int(u8_dev(i1, j1, k1), I4P), 255_I4P), R4P)
               sval = (1.0_R4P - tz) * ((1.0_R4P - ty) * ((1.0_R4P - tx) * s000 + tx * s100) + &
                                        ty             * ((1.0_R4P - tx) * s010 + tx * s110)) + &
                      tz             * ((1.0_R4P - ty) * ((1.0_R4P - tx) * s001 + tx * s101) + &
                                        ty             * ((1.0_R4P - tx) * s011 + tx * s111))
               lut_i = min(255_I4P, max(0_I4P, nint(sval, I4P))) + 1_I4P
               lut_i1 = lut_i
               tf_w = 0.0_R4P
               sig = lut_sigma_dev(lut_i)
            endif

            if (sig > 1.0e-6_R4P) then
               alpha_s = 1.0_R4P - exp(-sig * dt)
               if (use_fp32_i /= 0_I4P) then
                  cr_s = (1.0_R4P - tf_w) * lut_rgb_dev(1, lut_i) + tf_w * lut_rgb_dev(1, lut_i1)
                  cg_s = (1.0_R4P - tf_w) * lut_rgb_dev(2, lut_i) + tf_w * lut_rgb_dev(2, lut_i1)
                  cb_s = (1.0_R4P - tf_w) * lut_rgb_dev(3, lut_i) + tf_w * lut_rgb_dev(3, lut_i1)
               else
                  cr_s = lut_rgb_dev(1, lut_i)
                  cg_s = lut_rgb_dev(2, lut_i)
                  cb_s = lut_rgb_dev(3, lut_i)
               endif

               if (do_shade_i /= 0_I4P) then
                  ic = min(max(nint(fx, I4P), 1_I4P), nx)
                  jc = min(max(nint(fy, I4P), 1_I4P), ny)
                  kc = min(max(nint(fz, I4P), 1_I4P), nz)
                  im = max(1_I4P, ic - 1_I4P) ; ip = min(nx, ic + 1_I4P)
                  jm = max(1_I4P, jc - 1_I4P) ; jp = min(ny, jc + 1_I4P)
                  km = max(1_I4P, kc - 1_I4P) ; kp = min(nz, kc + 1_I4P)
                  if (use_fp32_i /= 0_I4P) then
                     gx = (v32_dev(ip, jc, kc) - v32_dev(im, jc, kc)) * inv_sp1 / real(max(ip - im, 1_I4P), R4P)
                     gy = (v32_dev(ic, jp, kc) - v32_dev(ic, jm, kc)) * inv_sp2 / real(max(jp - jm, 1_I4P), R4P)
                     gz = (v32_dev(ic, jc, kp) - v32_dev(ic, jc, km)) * inv_sp3 / real(max(kp - km, 1_I4P), R4P)
                     g2 = gx * gx + gy * gy + gz * gz
                  else
                     gx = real(iand(int(u8_dev(ip, jc, kc), I4P), 255_I4P) - iand(int(u8_dev(im, jc, kc), I4P), 255_I4P), R4P)
                     gy = real(iand(int(u8_dev(ic, jp, kc), I4P), 255_I4P) - iand(int(u8_dev(ic, jm, kc), I4P), 255_I4P), R4P)
                     gz = real(iand(int(u8_dev(ic, jc, kp), I4P), 255_I4P) - iand(int(u8_dev(ic, jc, km), I4P), 255_I4P), R4P)
                     g2 = gx * gx + gy * gy + gz * gz
                  endif
                  if ((use_fp32_i /= 0_I4P .and. g2 > 1.0e-12_R4P) .or. (use_fp32_i == 0_I4P .and. g2 > 1.0_R4P)) then
                     inv_g = 1.0_R4P / sqrt(g2)
                     gx = gx * inv_g ; gy = gy * inv_g ; gz = gz * inv_g
                     if (-(gx * rd1 + gy * rd2 + gz * rd3) < 0.0_R4P) then
                        gx = -gx ; gy = -gy ; gz = -gz
                     endif
                     ndl = max(0.0_R4P, gx * lkey1 + gy * lkey2 + gz * lkey3)
                     hv1 = lkey1 - rd1 ; hv2 = lkey2 - rd2 ; hv3 = lkey3 - rd3
                     inv_h = 1.0_R4P / max(sqrt(hv1 * hv1 + hv2 * hv2 + hv3 * hv3), 1.0e-20_R4P)
                     hv1 = hv1 * inv_h ; hv2 = hv2 * inv_h ; hv3 = hv3 * inv_h
                     ndh = max(0.0_R4P, gx * hv1 + gy * hv2 + gz * hv3)
                     shade_f = ambient + diffuse * ndl
                     if (ndl > 0.0_R4P .and. ndh > 1.0e-3_R4P) then
                        spec_f = specular * (ndh**shininess)
                     else
                        spec_f = 0.0_R4P
                     endif
                     cr_s = min(1.0_R4P, cr_s * shade_f + spec_f)
                     cg_s = min(1.0_R4P, cg_s * shade_f + spec_f)
                     cb_s = min(1.0_R4P, cb_s * shade_f + spec_f)
                  endif
               endif

               one_ma = 1.0_R4P - acc_a
               acc_r = acc_r + one_ma * alpha_s * cr_s
               acc_g = acc_g + one_ma * alpha_s * cg_s
               acc_b = acc_b + one_ma * alpha_s * cb_s
               acc_a = acc_a + one_ma * alpha_s
               if (acc_a >= 0.995_R4P) exit
            endif
            t = t_next
         enddo

         if (acc_a > 0.0_R4P) then
            one_ma = 1.0_R4P - acc_a
            rgb_dev(1, px, py) = min(1.0_R4P, max(0.0_R4P, acc_r + one_ma * rgb_dev(1, px, py)))
            rgb_dev(2, px, py) = min(1.0_R4P, max(0.0_R4P, acc_g + one_ma * rgb_dev(2, px, py)))
            rgb_dev(3, px, py) = min(1.0_R4P, max(0.0_R4P, acc_b + one_ma * rgb_dev(3, px, py)))
         endif
      enddo
   enddo
   endsubroutine raycast_volume_composite_dev
endmodule foresight_volume_render_kernels
