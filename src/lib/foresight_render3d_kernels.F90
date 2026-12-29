!< foresight_render3d_kernels, FUNDAL GPU-offloaded FP32 deferred Blinn-Phong + SSAO + 3x3 PCF shadow shading.

#include "fundal.H"

module foresight_render3d_kernels
!< foresight_render3d_kernels, FUNDAL GPU-offloaded FP32 deferred Blinn-Phong + SSAO + 3x3 PCF shadow shading.
!<
!< Offloads the screen-space deferred shading stage of `foresight_render3d::render_opaque` to GPU via FUNDAL with
!< paired OpenACC (`DEV_OAC`) and OpenMP target (`DEV_OMP`) directives and compile-time CPU fallback:
!< - Strictly FP32 (`R4P`) throughout (avoiding the 1:64 consumer-GPU FP64 ALU bottleneck).
!< - Module-level `shade_deferred_dev` with explicit-shape array dummies (never pointer dummies, `szaghi/FUNDAL#13`).
!< - Persistent `render3d_gpu_cache` with Fortran `final`izer so multi-frame orbits reuse GPU buffers with zero leaks.
use foresight_gpu, only : gpu_init, gpu_is_available, gpu_sync
use fundal, only : dev_alloc, dev_free, dev_memcpy_from_device, dev_memcpy_to_device, mydev
use penf, only : I4P, R4P

implicit none
private
public :: render3d_gpu_cache
public :: shade_deferred_dev
public :: shade_deferred_gpu

real(R4P), parameter :: Z_INF = 1.0e30_R4P

type :: render3d_gpu_cache
   !< Persistent FUNDAL device G-buffer cache reused across renders of the same resolution.
   integer(I4P)          :: w = 0_I4P, h = 0_I4P, sm_n = 0_I4P, nmat = 0_I4P
   real(R4P),    pointer :: rgb_dev(:,:,:)  => null()
   real(R4P),    pointer :: zbuf_dev(:,:)   => null()
   real(R4P),    pointer :: nbuf_dev(:,:,:) => null()
   real(R4P),    pointer :: abuf_dev(:,:,:) => null()
   integer(I4P), pointer :: mbuf_dev(:,:)   => null()
   real(R4P),    pointer :: smap_dev(:,:)   => null()
   real(R4P),    pointer :: mat_dev(:,:)    => null() !< `(5, nmat)`: amb, dif, spc, shi, two_sided(0/1).
   real(R4P),    pointer :: ssao_ang_dev(:) => null()
   real(R4P),    pointer :: ssao_rad_dev(:) => null()
   contains
      procedure, pass(self) :: release !< Free all persistent FUNDAL device G-buffers.
      final                 :: render3d_gpu_cache_finalize
endtype render3d_gpu_cache

contains
   subroutine render3d_gpu_cache_finalize(self)
   !< Automatic finalizer releasing persistent FUNDAL device G-buffers on scope exit.
   type(render3d_gpu_cache), intent(inout) :: self

   call self%release()
   endsubroutine render3d_gpu_cache_finalize

   subroutine release(self)
   !< Release all FUNDAL device allocations held in `self`.
   class(render3d_gpu_cache), intent(inout) :: self

   if (associated(self%rgb_dev))      call dev_free(self%rgb_dev, mydev)
   if (associated(self%zbuf_dev))     call dev_free(self%zbuf_dev, mydev)
   if (associated(self%nbuf_dev))     call dev_free(self%nbuf_dev, mydev)
   if (associated(self%abuf_dev))     call dev_free(self%abuf_dev, mydev)
   if (associated(self%mbuf_dev))     call dev_free(self%mbuf_dev, mydev)
   if (associated(self%smap_dev))     call dev_free(self%smap_dev, mydev)
   if (associated(self%mat_dev))      call dev_free(self%mat_dev, mydev)
   if (associated(self%ssao_ang_dev)) call dev_free(self%ssao_ang_dev, mydev)
   if (associated(self%ssao_rad_dev)) call dev_free(self%ssao_rad_dev, mydev)
   self%w = 0_I4P ; self%h = 0_I4P ; self%sm_n = 0_I4P ; self%nmat = 0_I4P
   endsubroutine release

   subroutine shade_deferred_gpu(cache, w, h, nmat, sm_n, rgb, zbuf, nbuf, abuf, mbuf, smap, mat_props, &
                                 ssao_ang, ssao_rad, do_ssao, ao_rad, ssao_strength, fy_p, sc_o, inv_fy, inv_so, &
                                 hw, hh, is_ortho, lkey, lfill, lrim, do_shad, shadow_bias, shadow_strength, &
                                 lr_w, lu_w, lf_w, sm_umin, sm_vmin, sm_inv_s, sm_tex_w, sm_diag, cpos, cr, cu, cf, &
                                 ran_on_gpu)
   !< Upload G-buffer to persistent FUNDAL cache, run `shade_deferred_dev` on GPU, and copy `rgb` back to host.
   type(render3d_gpu_cache), intent(inout)         :: cache
   integer(I4P),             intent(in)            :: w, h, nmat, sm_n
   real(R4P),                intent(inout), target :: rgb(3, w, h)
   real(R4P),                intent(in),    target :: zbuf(w, h), nbuf(3, w, h), abuf(3, w, h), smap(sm_n, sm_n)
   integer(I4P),             intent(in),    target :: mbuf(w, h)
   real(R4P),                intent(in),    target :: mat_props(5, nmat), ssao_ang(12), ssao_rad(12)
   logical,                  intent(in)            :: do_ssao, is_ortho, do_shad
   real(R4P),                intent(in)            :: ao_rad, ssao_strength, fy_p, sc_o, inv_fy, inv_so, hw, hh
   real(R4P),                intent(in)            :: lkey(3), lfill(3), lrim(3)
   real(R4P),                intent(in)            :: shadow_bias, shadow_strength
   real(R4P),                intent(in)            :: lr_w(3), lu_w(3), lf_w(3)
   real(R4P),                intent(in)            :: sm_umin, sm_vmin, sm_inv_s, sm_tex_w, sm_diag
   real(R4P),                intent(in)            :: cpos(3), cr(3), cu(3), cf(3)
   logical,                  intent(out)           :: ran_on_gpu
   integer(I4P)                                    :: ierr

   ran_on_gpu = .false.
   if (.not. gpu_is_available() .or. nmat < 1_I4P) return
   call gpu_init()

   if (cache%w /= w .or. cache%h /= h .or. .not. associated(cache%rgb_dev)) then
      if (associated(cache%rgb_dev))  call dev_free(cache%rgb_dev, mydev)
      if (associated(cache%zbuf_dev)) call dev_free(cache%zbuf_dev, mydev)
      if (associated(cache%nbuf_dev)) call dev_free(cache%nbuf_dev, mydev)
      if (associated(cache%abuf_dev)) call dev_free(cache%abuf_dev, mydev)
      if (associated(cache%mbuf_dev)) call dev_free(cache%mbuf_dev, mydev)
      call dev_alloc(fptr_dev=cache%rgb_dev,  ubounds=[3_I4P, w, h], ierr=ierr, label='r3d_rgb')
      call dev_alloc(fptr_dev=cache%zbuf_dev, ubounds=[w, h],        ierr=ierr, label='r3d_zbuf')
      call dev_alloc(fptr_dev=cache%nbuf_dev, ubounds=[3_I4P, w, h], ierr=ierr, label='r3d_nbuf')
      call dev_alloc(fptr_dev=cache%abuf_dev, ubounds=[3_I4P, w, h], ierr=ierr, label='r3d_abuf')
      call dev_alloc(fptr_dev=cache%mbuf_dev, ubounds=[w, h],        ierr=ierr, label='r3d_mbuf')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
      cache%w = w ; cache%h = h
   endif
   if (cache%sm_n /= sm_n .or. .not. associated(cache%smap_dev)) then
      if (associated(cache%smap_dev)) call dev_free(cache%smap_dev, mydev)
      call dev_alloc(fptr_dev=cache%smap_dev, ubounds=[sm_n, sm_n], ierr=ierr, label='r3d_smap')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
      cache%sm_n = sm_n
   endif
   if (cache%nmat /= nmat .or. .not. associated(cache%mat_dev)) then
      if (associated(cache%mat_dev)) call dev_free(cache%mat_dev, mydev)
      call dev_alloc(fptr_dev=cache%mat_dev, ubounds=[5_I4P, nmat], ierr=ierr, label='r3d_mat')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
      cache%nmat = nmat
   endif
   if (.not. associated(cache%ssao_ang_dev)) then
      call dev_alloc(fptr_dev=cache%ssao_ang_dev, ubounds=[12_I4P], ierr=ierr, label='r3d_ssao_ang')
      call dev_alloc(fptr_dev=cache%ssao_rad_dev, ubounds=[12_I4P], ierr=ierr, label='r3d_ssao_rad')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
      call dev_memcpy_to_device(dst=cache%ssao_ang_dev, src=ssao_ang, ierr=ierr)
      call dev_memcpy_to_device(dst=cache%ssao_rad_dev, src=ssao_rad, ierr=ierr)
   endif

   call dev_memcpy_to_device(dst=cache%rgb_dev,  src=rgb,       ierr=ierr)
   call dev_memcpy_to_device(dst=cache%zbuf_dev, src=zbuf,      ierr=ierr)
   call dev_memcpy_to_device(dst=cache%nbuf_dev, src=nbuf,      ierr=ierr)
   call dev_memcpy_to_device(dst=cache%abuf_dev, src=abuf,      ierr=ierr)
   call dev_memcpy_to_device(dst=cache%mbuf_dev, src=mbuf,      ierr=ierr)
   call dev_memcpy_to_device(dst=cache%smap_dev, src=smap,      ierr=ierr)
   call dev_memcpy_to_device(dst=cache%mat_dev,  src=mat_props, ierr=ierr)

   call shade_deferred_dev(w, h, nmat, sm_n, cache%rgb_dev, cache%zbuf_dev, cache%nbuf_dev, cache%abuf_dev, &
                           cache%mbuf_dev, cache%smap_dev, cache%mat_dev, cache%ssao_ang_dev, cache%ssao_rad_dev, &
                           merge(1_I4P, 0_I4P, do_ssao), ao_rad, ssao_strength, fy_p, sc_o, inv_fy, inv_so, &
                           hw, hh, merge(1_I4P, 0_I4P, is_ortho), &
                           lkey(1), lkey(2), lkey(3), lfill(1), lfill(2), lfill(3), lrim(1), lrim(2), lrim(3), &
                           merge(1_I4P, 0_I4P, do_shad), shadow_bias, shadow_strength, &
                           lr_w(1), lr_w(2), lr_w(3), lu_w(1), lu_w(2), lu_w(3), lf_w(1), lf_w(2), lf_w(3), &
                           sm_umin, sm_vmin, sm_inv_s, sm_tex_w, sm_diag, &
                           cpos(1), cpos(2), cpos(3), cr(1), cr(2), cr(3), cu(1), cu(2), cu(3), cf(1), cf(2), cf(3))
   call gpu_sync()
   call dev_memcpy_from_device(dst=rgb, src=cache%rgb_dev, ierr=ierr)
   ran_on_gpu = .true.
   endsubroutine shade_deferred_gpu

   subroutine shade_deferred_dev(w, h, nmat, sm_n, rgb_dev, zbuf_dev, nbuf_dev, abuf_dev, mbuf_dev, smap_dev, &
                                 mat_dev, ssao_ang_dev, ssao_rad_dev, &
                                 do_ssao_i, ao_rad, ssao_strength, fy_p, sc_o, inv_fy, inv_so, hw, hh, is_ortho_i, &
                                 lk1, lk2, lk3, lf1, lf2, lf3, lr1, lr2, lr3, &
                                 do_shad_i, shadow_bias, shadow_strength, &
                                 lrw1, lrw2, lrw3, luw1, luw2, luw3, lfw1, lfw2, lfw3, &
                                 sm_umin, sm_vmin, sm_inv_s, sm_tex_w, sm_diag, &
                                 cp1, cp2, cp3, cr1, cr2, cr3, cu1, cu2, cu3, cf1, cf2, cf3)
   !< FUNDAL device kernel: FP32 deferred studio Blinn-Phong + 12-tap SSAO + 3x3 PCF directional shadows.
   integer(I4P), intent(in)    :: w, h, nmat, sm_n
   real(R4P),    intent(inout) :: rgb_dev(3, w, h)
   real(R4P),    intent(in)    :: zbuf_dev(w, h), nbuf_dev(3, w, h), abuf_dev(3, w, h)
   integer(I4P), intent(in)    :: mbuf_dev(w, h)
   real(R4P),    intent(in)    :: smap_dev(sm_n, sm_n), mat_dev(5, nmat)
   real(R4P),    intent(in)    :: ssao_ang_dev(12), ssao_rad_dev(12)
   integer(I4P), intent(in)    :: do_ssao_i, is_ortho_i, do_shad_i
   real(R4P),    intent(in)    :: ao_rad, ssao_strength, fy_p, sc_o, inv_fy, inv_so, hw, hh
   real(R4P),    intent(in)    :: lk1, lk2, lk3, lf1, lf2, lf3, lr1, lr2, lr3
   real(R4P),    intent(in)    :: shadow_bias, shadow_strength
   real(R4P),    intent(in)    :: lrw1, lrw2, lrw3, luw1, luw2, luw3, lfw1, lfw2, lfw3
   real(R4P),    intent(in)    :: sm_umin, sm_vmin, sm_inv_s, sm_tex_w, sm_diag
   real(R4P),    intent(in)    :: cp1, cp2, cp3, cr1, cr2, cr3, cu1, cu2, cu3, cf1, cf2, cf3

   integer(I4P) :: px, py, i_m, s_k, sx_o, sy_o, pcf_dx, pcf_dy, sm_ix, sm_iy, sm_vis
   real(R4P)    :: z0_s, nx, ny, nz, vx, vy, vz, inv_v, hx, hy, hz, inv_h
   real(R4P)    :: ndl1, ndl2, ndh, rim, ao, amb, dif, spc, shi, spec_v
   real(R4P)    :: rad_px, ang_off, occ, rr_s, ox, oy, z_s, dz_s, range_w
   real(R4P)    :: xv_p, yv_p, pw1, pw2, pw3, su_f, sv_f, sd_f, sh_slope, sh_bias, sh_f, lit_f

   !$acc parallel loop independent gang vector collapse(2) &
   !$acc DEVICEVAR(rgb_dev, zbuf_dev, nbuf_dev, abuf_dev, mbuf_dev, smap_dev, mat_dev, ssao_ang_dev, ssao_rad_dev)
   !$omp OMPLOOP collapse(2) &
   !$omp private(i_m, s_k, sx_o, sy_o, pcf_dx, pcf_dy, sm_ix, sm_iy, sm_vis, &
   !$omp         z0_s, nx, ny, nz, vx, vy, vz, inv_v, hx, hy, hz, inv_h, &
   !$omp         ndl1, ndl2, ndh, rim, ao, amb, dif, spc, shi, spec_v, &
   !$omp         rad_px, ang_off, occ, rr_s, ox, oy, z_s, dz_s, range_w, &
   !$omp         xv_p, yv_p, pw1, pw2, pw3, su_f, sv_f, sd_f, sh_slope, sh_bias, sh_f, lit_f) &
   !$omp DEVICEPTR(rgb_dev, zbuf_dev, nbuf_dev, abuf_dev, mbuf_dev, smap_dev, mat_dev, ssao_ang_dev, ssao_rad_dev)
   do py = 1_I4P, h
      do px = 1_I4P, w
         i_m = mbuf_dev(px, py)
         if (i_m == 0_I4P) cycle
         z0_s = zbuf_dev(px, py)
         nx = nbuf_dev(1, px, py) ; ny = nbuf_dev(2, px, py) ; nz = nbuf_dev(3, px, py)
         if (is_ortho_i /= 0_I4P) then
            vx = 0.0_R4P ; vy = 0.0_R4P ; vz = -1.0_R4P
         else
            vx = -(real(px, R4P) - 0.5_R4P - hw) * inv_fy
            vy =  (real(py, R4P) - 0.5_R4P - hh) * inv_fy
            vz = -1.0_R4P
            inv_v = 1.0_R4P / sqrt(vx * vx + vy * vy + vz * vz)
            vx = vx * inv_v ; vy = vy * inv_v ; vz = vz * inv_v
         endif
         if (mat_dev(5, i_m) > 0.5_R4P) then
            if (nx * vx + ny * vy + nz * vz < 0.0_R4P) then
               nx = -nx ; ny = -ny ; nz = -nz
            endif
         endif

         ao = 1.0_R4P
         if (do_ssao_i /= 0_I4P .and. ao_rad > 1.0e-6_R4P) then
            if (is_ortho_i /= 0_I4P) then
               rad_px = ao_rad * sc_o
            else
               rad_px = ao_rad * fy_p / max(z0_s, 1.0e-6_R4P)
            endif
            rad_px = min(max(rad_px, 2.0_R4P), 24.0_R4P)
            ang_off = real(mod(iand(px * 73856093_I4P + py * 19349663_I4P, 1023_I4P), 360_I4P), R4P) * 0.017453292_R4P
            occ = 0.0_R4P
            do s_k = 1_I4P, 12_I4P
               rr_s = rad_px * ssao_rad_dev(s_k)
               ox = rr_s * cos(ssao_ang_dev(s_k) + ang_off)
               oy = rr_s * sin(ssao_ang_dev(s_k) + ang_off)
               sx_o = min(max(px + nint(ox, I4P), 1_I4P), w)
               sy_o = min(max(py + nint(oy, I4P), 1_I4P), h)
               z_s = zbuf_dev(sx_o, sy_o)
               if (z_s < Z_INF * 0.5_R4P) then
                  dz_s = z0_s - z_s
                  if (dz_s > 0.04_R4P * ao_rad .and. dz_s < 2.0_R4P * ao_rad) then
                     range_w = 1.0_R4P - dz_s / (2.0_R4P * ao_rad)
                     occ = occ + range_w
                  endif
               endif
            enddo
            ao = max(0.20_R4P, 1.0_R4P - ssao_strength * (occ / 12.0_R4P))
         endif

         amb = mat_dev(1, i_m) ; dif = mat_dev(2, i_m) ; spc = mat_dev(3, i_m) ; shi = mat_dev(4, i_m)
         ndl1 = max(0.0_R4P, nx * lk1 + ny * lk2 + nz * lk3)
         ndl2 = max(0.0_R4P, nx * lf1 + ny * lf2 + nz * lf3)
         rim  = max(0.0_R4P, nx * lr1 + ny * lr2 + nz * lr3)
         hx = lk1 + vx ; hy = lk2 + vy ; hz = lk3 + vz
         inv_h = 1.0_R4P / max(sqrt(hx * hx + hy * hy + hz * hz), 1.0e-20_R4P)
         hx = hx * inv_h ; hy = hy * inv_h ; hz = hz * inv_h
         ndh = max(0.0_R4P, nx * hx + ny * hy + nz * hz)
         if (ndl1 > 0.0_R4P .and. ndh > 1.0e-3_R4P) then
            spec_v = spc * (ndh**shi)
         else
            spec_v = 0.0_R4P
         endif

         sh_f = 1.0_R4P
         if (do_shad_i /= 0_I4P .and. ndl1 > 1.0e-4_R4P) then
            if (is_ortho_i /= 0_I4P) then
               xv_p = (real(px, R4P) - 0.5_R4P - hw) * inv_so
               yv_p = (hh - (real(py, R4P) - 0.5_R4P)) * inv_so
            else
               xv_p = (real(px, R4P) - 0.5_R4P - hw) * z0_s * inv_fy
               yv_p = (hh - (real(py, R4P) - 0.5_R4P)) * z0_s * inv_fy
            endif
            pw1 = cp1 + xv_p * cr1 + yv_p * cu1 + z0_s * cf1
            pw2 = cp2 + xv_p * cr2 + yv_p * cu2 + z0_s * cf2
            pw3 = cp3 + xv_p * cr3 + yv_p * cu3 + z0_s * cf3
            su_f = (pw1 * lrw1 + pw2 * lrw2 + pw3 * lrw3 - sm_umin) * sm_inv_s
            sv_f = (pw1 * luw1 + pw2 * luw2 + pw3 * luw3 - sm_vmin) * sm_inv_s
            sd_f =  pw1 * lfw1 + pw2 * lfw2 + pw3 * lfw3
            sm_ix = int(floor(su_f), I4P) + 1_I4P
            sm_iy = int(floor(sv_f), I4P) + 1_I4P
            if (sm_ix >= 1_I4P .and. sm_ix <= sm_n .and. sm_iy >= 1_I4P .and. sm_iy <= sm_n) then
               sh_slope = sqrt(max(0.0_R4P, 1.0_R4P - ndl1 * ndl1)) / max(ndl1, 0.15_R4P)
               sh_bias = max(shadow_bias * sm_diag, 1.5_R4P * sm_tex_w * min(sh_slope, 4.0_R4P) + 0.5_R4P * sm_tex_w)
               sm_vis = 0_I4P
               do pcf_dy = -1_I4P, 1_I4P
                  do pcf_dx = -1_I4P, 1_I4P
                     if (sd_f - sh_bias <= smap_dev(min(max(sm_ix + pcf_dx, 1_I4P), sm_n), &
                                                    min(max(sm_iy + pcf_dy, 1_I4P), sm_n))) then
                        sm_vis = sm_vis + 1_I4P
                     endif
                  enddo
               enddo
               sh_f = (1.0_R4P - shadow_strength) + shadow_strength * (real(sm_vis, R4P) / 9.0_R4P)
            endif
         endif

         lit_f = amb * ao + dif * (0.78_R4P * ndl1 * sh_f + 0.22_R4P * ndl2) * (0.5_R4P + 0.5_R4P * ao) + 0.08_R4P * rim
         rgb_dev(1, px, py) = min(1.0_R4P, max(0.0_R4P, abuf_dev(1, px, py) * lit_f + spec_v * sh_f))
         rgb_dev(2, px, py) = min(1.0_R4P, max(0.0_R4P, abuf_dev(2, px, py) * lit_f + spec_v * sh_f))
         rgb_dev(3, px, py) = min(1.0_R4P, max(0.0_R4P, abuf_dev(3, px, py) * lit_f + spec_v * sh_f))
      enddo
   enddo
   endsubroutine shade_deferred_dev
endmodule foresight_render3d_kernels
