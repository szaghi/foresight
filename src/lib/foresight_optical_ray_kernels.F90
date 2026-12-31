!< foresight_optical_ray_kernels, FUNDAL GPU-offloaded FP32 curved-ray Gladstone-Dale and oblique paraxial raytracer.

#include "fundal.H"

module foresight_optical_ray_kernels
!< foresight_optical_ray_kernels, FUNDAL GPU-offloaded FP32 curved-ray Gladstone-Dale and oblique paraxial raytracer.
!<
!< Integrates the eikonal ray equation `dx/ds = d`, `d(n*d)/ds = K * grad(rho)` (`n = 1 + K*rho`) through a uniform
!< FP32 3D density volume using perturbation canonical momentum `dv = n*d - n_ref*d0` (avoiding FP32 cancellation for
!< small `Delta n ~ 1e-4`) and classical 4th-order Runge-Kutta (RK4), or performs exact arbitrary-angle paraxial
!< line-of-sight integration when `paraxial_i /= 0`. Zero GPU atomics: outputs exit deflections `(eps_u, eps_v)`,
!< optical path length `opl`, and detector-plane hit coordinates `(u_hit, v_hit)` for deterministic host-side splatting.
use penf, only : I4P, R4P

implicit none
private
public :: optical_raytrace_dev

real(R4P), parameter :: Z_INF = 1.0e30_R4P

contains
   subroutine optical_raytrace_dev(nx, ny, nz, nu, nv, rho_dev, eps_u_dev, eps_v_dev, opl_dev, u_hit_dev, v_hit_dev, &
                                   vlo1, vlo2, vlo3, vhi1, vhi2, vhi3, inv_sp1, inv_sp2, inv_sp3, &
                                   org1, org2, org3, u1, u2, u3, v1, v2, v3, w1, w2, w3, &
                                   width, height, k_gd, rho_ref, n_ref, step_s, l_screen, w_plane, paraxial_i)
   !< FUNDAL device kernel: trace `nu x nv` parallel collimated rays through FP32 density field `rho_dev(nx,ny,nz)`.
   integer(I4P), intent(in)  :: nx, ny, nz, nu, nv
   real(R4P),    intent(in)  :: rho_dev(nx, ny, nz)
   real(R4P),    intent(out) :: eps_u_dev(nu, nv), eps_v_dev(nu, nv), opl_dev(nu, nv)
   real(R4P),    intent(out) :: u_hit_dev(nu, nv), v_hit_dev(nu, nv)
   real(R4P),    intent(in)  :: vlo1, vlo2, vlo3, vhi1, vhi2, vhi3, inv_sp1, inv_sp2, inv_sp3
   real(R4P),    intent(in)  :: org1, org2, org3, u1, u2, u3, v1, v2, v3, w1, w2, w3
   real(R4P),    intent(in)  :: width, height, k_gd, rho_ref, n_ref, step_s, l_screen, w_plane
   integer(I4P), intent(in)  :: paraxial_i

   integer(I4P) :: iu, iv, nsteps, st, i0, j0, k0, i1, j1, k1, im, ip, jm, jp, km, kp, stage
   real(R4P)    :: du_px, dv_px, u0, v0, ro1, ro2, ro3, iw1, iw2, iw3
   real(R4P)    :: t0x, t1x, t0y, t1y, t0z, t1z, tmin, tmax, t, t_next, ds
   real(R4P)    :: x1, x2, x3, dv1, dv2, dv3, d1, d2, d3, vmag, inv_v, opl_acc
   real(R4P)    :: kx1, kx2, kx3, kv1, kv2, kv3
   real(R4P)    :: ax1, ax2, ax3, av1, av2, av3
   real(R4P)    :: px1, px2, px3, qv1, qv2, qv3, fx, fy, fz, tx, ty, tz
   real(R4P)    :: s000, s100, s010, s110, s001, s101, s011, s111, rval, gx, gy, gz
   real(R4P)    :: w00, w10, w01, w11, fm, f0, f1, fp
   real(R4P)    :: w_det, s_det, xh1, xh2, xh3, inv_nref, du_sum, dv_sum, dw_ex, n_ex, kopl, c_rk

   du_px = width / real(max(nu, 1_I4P), R4P)
   dv_px = height / real(max(nv, 1_I4P), R4P)
   inv_nref = 1.0_R4P / max(n_ref, 1.0e-6_R4P)
   w_det = w_plane + l_screen
   if (abs(w1) > 1.0e-12_R4P) then ; iw1 = 1.0_R4P / w1 ; else ; iw1 = 0.0_R4P ; endif
   if (abs(w2) > 1.0e-12_R4P) then ; iw2 = 1.0_R4P / w2 ; else ; iw2 = 0.0_R4P ; endif
   if (abs(w3) > 1.0e-12_R4P) then ; iw3 = 1.0_R4P / w3 ; else ; iw3 = 0.0_R4P ; endif

   !$acc parallel loop independent gang vector collapse(2) &
   !$acc DEVICEVAR(rho_dev, eps_u_dev, eps_v_dev, opl_dev, u_hit_dev, v_hit_dev)
   !$omp OMPLOOP collapse(2) &
   !$omp private(nsteps, st, i0, j0, k0, i1, j1, k1, im, ip, jm, jp, km, kp, stage, &
   !$omp         u0, v0, ro1, ro2, ro3, t0x, t1x, t0y, t1y, t0z, t1z, tmin, tmax, t, t_next, ds, &
   !$omp         x1, x2, x3, dv1, dv2, dv3, d1, d2, d3, vmag, inv_v, opl_acc, &
   !$omp         kx1, kx2, kx3, kv1, kv2, kv3, ax1, ax2, ax3, av1, av2, av3, &
   !$omp         px1, px2, px3, qv1, qv2, qv3, fx, fy, fz, tx, ty, tz, &
   !$omp         s000, s100, s010, s110, s001, s101, s011, s111, rval, gx, gy, gz, &
   !$omp         w00, w10, w01, w11, fm, f0, f1, fp, &
   !$omp         s_det, xh1, xh2, xh3, du_sum, dv_sum, dw_ex, n_ex, kopl, c_rk) &
   !$omp DEVICEPTR(rho_dev, eps_u_dev, eps_v_dev, opl_dev, u_hit_dev, v_hit_dev)
   do iv = 1_I4P, nv
      do iu = 1_I4P, nu
         u0 = -0.5_R4P * width + (real(iu, R4P) - 0.5_R4P) * du_px
         v0 = -0.5_R4P * height + (real(iv, R4P) - 0.5_R4P) * dv_px
         ro1 = org1 + u0 * u1 + v0 * v1
         ro2 = org2 + u0 * u2 + v0 * v2
         ro3 = org3 + u0 * u3 + v0 * v3

         ! Ray-AABB intersection along collimated direction w
         if (abs(w1) > 1.0e-12_R4P) then
            t0x = (vlo1 - ro1) * iw1 ; t1x = (vhi1 - ro1) * iw1
         elseif (ro1 < vlo1 .or. ro1 > vhi1) then
            eps_u_dev(iu, iv) = 0.0_R4P ; eps_v_dev(iu, iv) = 0.0_R4P ; opl_dev(iu, iv) = 0.0_R4P
            u_hit_dev(iu, iv) = u0 ; v_hit_dev(iu, iv) = v0
            cycle
         else
            t0x = -Z_INF ; t1x = Z_INF
         endif
         if (abs(w2) > 1.0e-12_R4P) then
            t0y = (vlo2 - ro2) * iw2 ; t1y = (vhi2 - ro2) * iw2
         elseif (ro2 < vlo2 .or. ro2 > vhi2) then
            eps_u_dev(iu, iv) = 0.0_R4P ; eps_v_dev(iu, iv) = 0.0_R4P ; opl_dev(iu, iv) = 0.0_R4P
            u_hit_dev(iu, iv) = u0 ; v_hit_dev(iu, iv) = v0
            cycle
         else
            t0y = -Z_INF ; t1y = Z_INF
         endif
         if (abs(w3) > 1.0e-12_R4P) then
            t0z = (vlo3 - ro3) * iw3 ; t1z = (vhi3 - ro3) * iw3
         elseif (ro3 < vlo3 .or. ro3 > vhi3) then
            eps_u_dev(iu, iv) = 0.0_R4P ; eps_v_dev(iu, iv) = 0.0_R4P ; opl_dev(iu, iv) = 0.0_R4P
            u_hit_dev(iu, iv) = u0 ; v_hit_dev(iu, iv) = v0
            cycle
         else
            t0z = -Z_INF ; t1z = Z_INF
         endif

         tmin = max(min(t0x, t1x), max(min(t0y, t1y), min(t0z, t1z)))
         tmax = min(max(t0x, t1x), min(max(t0y, t1y), max(t0z, t1z)))
         if (tmax <= tmin + 1.0e-6_R4P) then
            eps_u_dev(iu, iv) = 0.0_R4P ; eps_v_dev(iu, iv) = 0.0_R4P ; opl_dev(iu, iv) = 0.0_R4P
            u_hit_dev(iu, iv) = u0 ; v_hit_dev(iu, iv) = v0
            cycle
         endif

         if (paraxial_i /= 0_I4P) then
            ! Straight-ray arbitrary oblique-angle LOS integration
            opl_acc = 0.0_R4P ; du_sum = 0.0_R4P ; dv_sum = 0.0_R4P
            t = tmin
            nsteps = int((tmax - tmin) / step_s, I4P) + 4_I4P
            st = 0_I4P
            do while (t < tmax .and. st < nsteps)
               st = st + 1_I4P
               t_next = min(t + step_s, tmax)
               ds = t_next - t
               if (ds <= 1.0e-7_R4P) exit
               px1 = ro1 + (t + 0.5_R4P * ds) * w1
               px2 = ro2 + (t + 0.5_R4P * ds) * w2
               px3 = ro3 + (t + 0.5_R4P * ds) * w3
               fx = (px1 - vlo1) * inv_sp1 + 0.5_R4P
               fy = (px2 - vlo2) * inv_sp2 + 0.5_R4P
               fz = (px3 - vlo3) * inv_sp3 + 0.5_R4P
               i0 = min(max(int(floor(fx), I4P), 1_I4P), nx - 1_I4P) ; i1 = i0 + 1_I4P
               tx = min(max(fx - real(i0, R4P), 0.0_R4P), 1.0_R4P)
               j0 = min(max(int(floor(fy), I4P), 1_I4P), ny - 1_I4P) ; j1 = j0 + 1_I4P
               ty = min(max(fy - real(j0, R4P), 0.0_R4P), 1.0_R4P)
               k0 = min(max(int(floor(fz), I4P), 1_I4P), nz - 1_I4P) ; k1 = k0 + 1_I4P
               tz = min(max(fz - real(k0, R4P), 0.0_R4P), 1.0_R4P)
               im = max(i0 - 1_I4P, 1_I4P) ; ip = min(i1 + 1_I4P, nx)
               jm = max(j0 - 1_I4P, 1_I4P) ; jp = min(j1 + 1_I4P, ny)
               km = max(k0 - 1_I4P, 1_I4P) ; kp = min(k1 + 1_I4P, nz)
               s000 = rho_dev(i0, j0, k0) ; s100 = rho_dev(i1, j0, k0)
               s010 = rho_dev(i0, j1, k0) ; s110 = rho_dev(i1, j1, k0)
               s001 = rho_dev(i0, j0, k1) ; s101 = rho_dev(i1, j0, k1)
               s011 = rho_dev(i0, j1, k1) ; s111 = rho_dev(i1, j1, k1)
               w00 = (1.0_R4P - ty) * (1.0_R4P - tz) ; w10 = ty * (1.0_R4P - tz)
               w01 = (1.0_R4P - ty) * tz             ; w11 = ty * tz
               fm = w00*rho_dev(im,j0,k0) + w10*rho_dev(im,j1,k0) + w01*rho_dev(im,j0,k1) + w11*rho_dev(im,j1,k1)
               f0 = w00*s000 + w10*s010 + w01*s001 + w11*s011
               f1 = w00*s100 + w10*s110 + w01*s101 + w11*s111
               fp = w00*rho_dev(ip,j0,k0) + w10*rho_dev(ip,j1,k0) + w01*rho_dev(ip,j0,k1) + w11*rho_dev(ip,j1,k1)
               rval = (1.0_R4P - tx) * f0 + tx * f1
               if (i0 > 1_I4P .and. i1 < nx) then
                  gx = ((-(3.0_R4P*tx*tx - 6.0_R4P*tx + 2.0_R4P)*fm + 3.0_R4P*(3.0_R4P*tx*tx - 4.0_R4P*tx - 1.0_R4P)*f0 - &
                         3.0_R4P*(3.0_R4P*tx*tx - 2.0_R4P*tx - 2.0_R4P)*f1 + (3.0_R4P*tx*tx - 1.0_R4P)*fp) / 6.0_R4P) * inv_sp1
               else
                  gx = ((1.0_R4P - tx)*(f1 - fm)/real(i1 - im, R4P) + tx*(fp - f0)/real(ip - i0, R4P)) * inv_sp1
               endif
               w00 = (1.0_R4P - tx) * (1.0_R4P - tz) ; w10 = tx * (1.0_R4P - tz)
               w01 = (1.0_R4P - tx) * tz             ; w11 = tx * tz
               fm = w00*rho_dev(i0,jm,k0) + w10*rho_dev(i1,jm,k0) + w01*rho_dev(i0,jm,k1) + w11*rho_dev(i1,jm,k1)
               f0 = w00*s000 + w10*s100 + w01*s001 + w11*s101
               f1 = w00*s010 + w10*s110 + w01*s011 + w11*s111
               fp = w00*rho_dev(i0,jp,k0) + w10*rho_dev(i1,jp,k0) + w01*rho_dev(i0,jp,k1) + w11*rho_dev(i1,jp,k1)
               if (j0 > 1_I4P .and. j1 < ny) then
                  gy = ((-(3.0_R4P*ty*ty - 6.0_R4P*ty + 2.0_R4P)*fm + 3.0_R4P*(3.0_R4P*ty*ty - 4.0_R4P*ty - 1.0_R4P)*f0 - &
                         3.0_R4P*(3.0_R4P*ty*ty - 2.0_R4P*ty - 2.0_R4P)*f1 + (3.0_R4P*ty*ty - 1.0_R4P)*fp) / 6.0_R4P) * inv_sp2
               else
                  gy = ((1.0_R4P - ty)*(f1 - fm)/real(j1 - jm, R4P) + ty*(fp - f0)/real(jp - j0, R4P)) * inv_sp2
               endif
               w00 = (1.0_R4P - tx) * (1.0_R4P - ty) ; w10 = tx * (1.0_R4P - ty)
               w01 = (1.0_R4P - tx) * ty             ; w11 = tx * ty
               fm = w00*rho_dev(i0,j0,km) + w10*rho_dev(i1,j0,km) + w01*rho_dev(i0,j1,km) + w11*rho_dev(i1,j1,km)
               f0 = w00*s000 + w10*s100 + w01*s010 + w11*s110
               f1 = w00*s001 + w10*s101 + w01*s011 + w11*s111
               fp = w00*rho_dev(i0,j0,kp) + w10*rho_dev(i1,j0,kp) + w01*rho_dev(i0,j1,kp) + w11*rho_dev(i1,j1,kp)
               if (k0 > 1_I4P .and. k1 < nz) then
                  gz = ((-(3.0_R4P*tz*tz - 6.0_R4P*tz + 2.0_R4P)*fm + 3.0_R4P*(3.0_R4P*tz*tz - 4.0_R4P*tz - 1.0_R4P)*f0 - &
                         3.0_R4P*(3.0_R4P*tz*tz - 2.0_R4P*tz - 2.0_R4P)*f1 + (3.0_R4P*tz*tz - 1.0_R4P)*fp) / 6.0_R4P) * inv_sp3
               else
                  gz = ((1.0_R4P - tz)*(f1 - fm)/real(k1 - km, R4P) + tz*(fp - f0)/real(kp - k0, R4P)) * inv_sp3
               endif
               opl_acc = opl_acc + k_gd * (rval - rho_ref) * ds
               du_sum = du_sum + (gx * u1 + gy * u2 + gz * u3) * ds
               dv_sum = dv_sum + (gx * v1 + gy * v2 + gz * v3) * ds
               t = t_next
            enddo
            eps_u_dev(iu, iv) = (k_gd * inv_nref) * du_sum
            eps_v_dev(iu, iv) = (k_gd * inv_nref) * dv_sum
            opl_dev(iu, iv) = opl_acc
            u_hit_dev(iu, iv) = u0 + l_screen * eps_u_dev(iu, iv)
            v_hit_dev(iu, iv) = v0 + l_screen * eps_v_dev(iu, iv)
         else
            ! Nonlinear RK4 curved-ray eikonal integration in perturbation canonical momentum dv = n*d - n_ref*w
            x1 = ro1 + tmin * w1 ; x2 = ro2 + tmin * w2 ; x3 = ro3 + tmin * w3
            dv1 = 0.0_R4P ; dv2 = 0.0_R4P ; dv3 = 0.0_R4P
            opl_acc = 0.0_R4P
            nsteps = int(2.5_R4P * (tmax - tmin) / step_s, I4P) + 16_I4P
            ds = step_s
            do st = 1_I4P, nsteps
               ax1 = 0.0_R4P ; ax2 = 0.0_R4P ; ax3 = 0.0_R4P
               av1 = 0.0_R4P ; av2 = 0.0_R4P ; av3 = 0.0_R4P
               kopl = 0.0_R4P
               kx1 = 0.0_R4P ; kx2 = 0.0_R4P ; kx3 = 0.0_R4P
               kv1 = 0.0_R4P ; kv2 = 0.0_R4P ; kv3 = 0.0_R4P
               do stage = 1_I4P, 4_I4P
                  if (stage == 1_I4P) then
                     px1 = x1 ; px2 = x2 ; px3 = x3
                     qv1 = dv1 ; qv2 = dv2 ; qv3 = dv3
                     c_rk = 1.0_R4P / 6.0_R4P
                  elseif (stage == 2_I4P .or. stage == 3_I4P) then
                     px1 = x1 + 0.5_R4P * ds * kx1
                     px2 = x2 + 0.5_R4P * ds * kx2
                     px3 = x3 + 0.5_R4P * ds * kx3
                     qv1 = dv1 + 0.5_R4P * ds * kv1
                     qv2 = dv2 + 0.5_R4P * ds * kv2
                     qv3 = dv3 + 0.5_R4P * ds * kv3
                     c_rk = 2.0_R4P / 6.0_R4P
                  else
                     px1 = x1 + ds * kx1
                     px2 = x2 + ds * kx2
                     px3 = x3 + ds * kx3
                     qv1 = dv1 + ds * kv1
                     qv2 = dv2 + ds * kv2
                     qv3 = dv3 + ds * kv3
                     c_rk = 1.0_R4P / 6.0_R4P
                  endif

                  d1 = n_ref * w1 + qv1 ; d2 = n_ref * w2 + qv2 ; d3 = n_ref * w3 + qv3
                  vmag = sqrt(d1 * d1 + d2 * d2 + d3 * d3)
                  inv_v = 1.0_R4P / max(vmag, 1.0e-12_R4P)
                  kx1 = d1 * inv_v ; kx2 = d2 * inv_v ; kx3 = d3 * inv_v

                  if (px1 >= vlo1 .and. px1 <= vhi1 .and. px2 >= vlo2 .and. px2 <= vhi2 .and. &
                      px3 >= vlo3 .and. px3 <= vhi3) then
                     fx = (px1 - vlo1) * inv_sp1 + 0.5_R4P
                     fy = (px2 - vlo2) * inv_sp2 + 0.5_R4P
                     fz = (px3 - vlo3) * inv_sp3 + 0.5_R4P
                     i0 = min(max(int(floor(fx), I4P), 1_I4P), nx - 1_I4P) ; i1 = i0 + 1_I4P
                     tx = min(max(fx - real(i0, R4P), 0.0_R4P), 1.0_R4P)
                     j0 = min(max(int(floor(fy), I4P), 1_I4P), ny - 1_I4P) ; j1 = j0 + 1_I4P
                     ty = min(max(fy - real(j0, R4P), 0.0_R4P), 1.0_R4P)
                     k0 = min(max(int(floor(fz), I4P), 1_I4P), nz - 1_I4P) ; k1 = k0 + 1_I4P
                     tz = min(max(fz - real(k0, R4P), 0.0_R4P), 1.0_R4P)
                     im = max(i0 - 1_I4P, 1_I4P) ; ip = min(i1 + 1_I4P, nx)
                     jm = max(j0 - 1_I4P, 1_I4P) ; jp = min(j1 + 1_I4P, ny)
                     km = max(k0 - 1_I4P, 1_I4P) ; kp = min(k1 + 1_I4P, nz)
                     s000 = rho_dev(i0, j0, k0) ; s100 = rho_dev(i1, j0, k0)
                     s010 = rho_dev(i0, j1, k0) ; s110 = rho_dev(i1, j1, k0)
                     s001 = rho_dev(i0, j0, k1) ; s101 = rho_dev(i1, j0, k1)
                     s011 = rho_dev(i0, j1, k1) ; s111 = rho_dev(i1, j1, k1)
                     w00 = (1.0_R4P - ty) * (1.0_R4P - tz) ; w10 = ty * (1.0_R4P - tz)
                     w01 = (1.0_R4P - ty) * tz             ; w11 = ty * tz
                     fm = w00*rho_dev(im,j0,k0) + w10*rho_dev(im,j1,k0) + w01*rho_dev(im,j0,k1) + w11*rho_dev(im,j1,k1)
                     f0 = w00*s000 + w10*s010 + w01*s001 + w11*s011
                     f1 = w00*s100 + w10*s110 + w01*s101 + w11*s111
                     fp = w00*rho_dev(ip,j0,k0) + w10*rho_dev(ip,j1,k0) + w01*rho_dev(ip,j0,k1) + w11*rho_dev(ip,j1,k1)
                     rval = (1.0_R4P - tx) * f0 + tx * f1
                     if (i0 > 1_I4P .and. i1 < nx) then
                        gx = ((-(3.0_R4P*tx*tx - 6.0_R4P*tx + 2.0_R4P)*fm + &
                               3.0_R4P*(3.0_R4P*tx*tx - 4.0_R4P*tx - 1.0_R4P)*f0 - &
                               3.0_R4P*(3.0_R4P*tx*tx - 2.0_R4P*tx - 2.0_R4P)*f1 + &
                               (3.0_R4P*tx*tx - 1.0_R4P)*fp) / 6.0_R4P) * inv_sp1
                     else
                        gx = ((1.0_R4P - tx)*(f1 - fm)/real(i1 - im, R4P) + tx*(fp - f0)/real(ip - i0, R4P)) * inv_sp1
                     endif
                     w00 = (1.0_R4P - tx) * (1.0_R4P - tz) ; w10 = tx * (1.0_R4P - tz)
                     w01 = (1.0_R4P - tx) * tz             ; w11 = tx * tz
                     fm = w00*rho_dev(i0,jm,k0) + w10*rho_dev(i1,jm,k0) + w01*rho_dev(i0,jm,k1) + w11*rho_dev(i1,jm,k1)
                     f0 = w00*s000 + w10*s100 + w01*s001 + w11*s101
                     f1 = w00*s010 + w10*s110 + w01*s011 + w11*s111
                     fp = w00*rho_dev(i0,jp,k0) + w10*rho_dev(i1,jp,k0) + w01*rho_dev(i0,jp,k1) + w11*rho_dev(i1,jp,k1)
                     if (j0 > 1_I4P .and. j1 < ny) then
                        gy = ((-(3.0_R4P*ty*ty - 6.0_R4P*ty + 2.0_R4P)*fm + &
                               3.0_R4P*(3.0_R4P*ty*ty - 4.0_R4P*ty - 1.0_R4P)*f0 - &
                               3.0_R4P*(3.0_R4P*ty*ty - 2.0_R4P*ty - 2.0_R4P)*f1 + &
                               (3.0_R4P*ty*ty - 1.0_R4P)*fp) / 6.0_R4P) * inv_sp2
                     else
                        gy = ((1.0_R4P - ty)*(f1 - fm)/real(j1 - jm, R4P) + ty*(fp - f0)/real(jp - j0, R4P)) * inv_sp2
                     endif
                     w00 = (1.0_R4P - tx) * (1.0_R4P - ty) ; w10 = tx * (1.0_R4P - ty)
                     w01 = (1.0_R4P - tx) * ty             ; w11 = tx * ty
                     fm = w00*rho_dev(i0,j0,km) + w10*rho_dev(i1,j0,km) + w01*rho_dev(i0,j1,km) + w11*rho_dev(i1,j1,km)
                     f0 = w00*s000 + w10*s100 + w01*s010 + w11*s110
                     f1 = w00*s001 + w10*s101 + w01*s011 + w11*s111
                     fp = w00*rho_dev(i0,j0,kp) + w10*rho_dev(i1,j0,kp) + w01*rho_dev(i0,j1,kp) + w11*rho_dev(i1,j1,kp)
                     if (k0 > 1_I4P .and. k1 < nz) then
                        gz = ((-(3.0_R4P*tz*tz - 6.0_R4P*tz + 2.0_R4P)*fm + &
                               3.0_R4P*(3.0_R4P*tz*tz - 4.0_R4P*tz - 1.0_R4P)*f0 - &
                               3.0_R4P*(3.0_R4P*tz*tz - 2.0_R4P*tz - 2.0_R4P)*f1 + &
                               (3.0_R4P*tz*tz - 1.0_R4P)*fp) / 6.0_R4P) * inv_sp3
                     else
                        gz = ((1.0_R4P - tz)*(f1 - fm)/real(k1 - km, R4P) + tz*(fp - f0)/real(kp - k0, R4P)) * inv_sp3
                     endif
                     kv1 = k_gd * gx ; kv2 = k_gd * gy ; kv3 = k_gd * gz
                     kopl = kopl + c_rk * k_gd * (rval - rho_ref)
                  else
                     kv1 = 0.0_R4P ; kv2 = 0.0_R4P ; kv3 = 0.0_R4P
                  endif

                  ax1 = ax1 + c_rk * kx1 ; ax2 = ax2 + c_rk * kx2 ; ax3 = ax3 + c_rk * kx3
                  av1 = av1 + c_rk * kv1 ; av2 = av2 + c_rk * kv2 ; av3 = av3 + c_rk * kv3
               enddo

               x1 = x1 + ds * ax1 ; x2 = x2 + ds * ax2 ; x3 = x3 + ds * ax3
               dv1 = dv1 + ds * av1 ; dv2 = dv2 + ds * av2 ; dv3 = dv3 + ds * av3
               opl_acc = opl_acc + ds * kopl

               if (st > 1_I4P) then
                  if (x1 < vlo1 .or. x1 > vhi1 .or. x2 < vlo2 .or. x2 > vhi2 .or. x3 < vlo3 .or. x3 > vhi3) exit
               endif
            enddo

            d1 = n_ref * w1 + dv1 ; d2 = n_ref * w2 + dv2 ; d3 = n_ref * w3 + dv3
            n_ex = sqrt(d1 * d1 + d2 * d2 + d3 * d3)
            inv_v = 1.0_R4P / max(n_ex, 1.0e-12_R4P)
            d1 = d1 * inv_v ; d2 = d2 * inv_v ; d3 = d3 * inv_v
            eps_u_dev(iu, iv) = (dv1 * u1 + dv2 * u2 + dv3 * u3) * inv_v
            eps_v_dev(iu, iv) = (dv1 * v1 + dv2 * v2 + dv3 * v3) * inv_v
            opl_dev(iu, iv) = opl_acc

            ! Project straight exit ray onto planar detector screen at w = w_plane + l_screen
            dw_ex = d1 * w1 + d2 * w2 + d3 * w3
            if (dw_ex > 1.0e-4_R4P) then
               s_det = (w_det - (x1 * w1 + x2 * w2 + x3 * w3)) / dw_ex
               xh1 = x1 + s_det * d1 ; xh2 = x2 + s_det * d2 ; xh3 = x3 + s_det * d3
               u_hit_dev(iu, iv) = (xh1 - org1) * u1 + (xh2 - org2) * u2 + (xh3 - org3) * u3
               v_hit_dev(iu, iv) = (xh1 - org1) * v1 + (xh2 - org2) * v2 + (xh3 - org3) * v3
            else
               u_hit_dev(iu, iv) = Z_INF ; v_hit_dev(iu, iv) = Z_INF
            endif
         endif
      enddo
   enddo
   endsubroutine optical_raytrace_dev
endmodule foresight_optical_ray_kernels
