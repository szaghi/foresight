!< foresight_render3d_kernels, FUNDAL GPU-offloaded FP32 3D tile rasterization, shadow mapping, and deferred shading.

#include "fundal.H"

module foresight_render3d_kernels
!< foresight_render3d_kernels, FUNDAL GPU-offloaded FP32 3D tile rasterization, shadow mapping, and deferred shading.
!<
!< Offloads the opaque 32x32 tile-binned triangle rasterizer, orthographic directional shadow-map rasterizer, and
!< screen-space deferred Blinn-Phong + 12-tap SSAO + 3x3 PCF shadow shading of `foresight_render3d` to GPU via FUNDAL
!< with paired OpenACC (`DEV_OAC`) and OpenMP target (`DEV_OMP`) directives and compile-time CPU fallback:
!< - Zero GPU atomics: CPU bins triangles deterministically in ascending ID order into 32x32 screen tiles; each GPU
!<   pixel traverses only its tile's list in ascending order (exact tie-breaking, 0 bit diffs across runs).
!< - Strictly FP32 (`R4P`) throughout (avoiding the 1:64 consumer-GPU FP64 ALU bottleneck).
!< - Module-level `*_dev` kernels with explicit-shape array dummies (never pointer dummies, `szaghi/FUNDAL#13`).
!< - Persistent `render3d_gpu_cache` with Fortran `final`izer so multi-frame orbits reuse GPU buffers with zero leaks
!<   and eliminate `W x H` host-to-device G-buffer and shadow-map transfers.
use foresight_gpu, only : gpu_init, gpu_is_available, gpu_sync
use fundal, only : dev_alloc, dev_free, dev_memcpy_from_device, dev_memcpy_to_device, mydev
use penf, only : I1P, I4P, I8P, R4P

implicit none
private
public :: rasterize_shadow_map_dev
public :: rasterize_tiles_dev
public :: render3d_gpu_cache
public :: render_opaque_gpu
public :: render_translucent_gpu
public :: render_translucent_kbuf_dev
public :: shade_deferred_dev
public :: shade_deferred_gpu

integer(I4P), parameter :: TILE_SIZE     = 32_I4P
integer(I4P), parameter :: GPU_TILE_SIZE = 8_I4P
integer(I4P), parameter :: K_TRANS       = 8_I4P
integer(I4P), parameter :: BRICK_SIZE    = 8_I4P
real(R4P),    parameter :: Z_INF         = 1.0e30_R4P

type :: render3d_gpu_cache
   !< Persistent FUNDAL device G-buffer, shadow-map, material, and triangle-tile cache reused across renders.
   integer(I4P)          :: w = 0_I4P, h = 0_I4P, sm_n = 0_I4P, nmat = 0_I4P
   integer(I4P)          :: cap_tri = 0_I4P, cap_tiles = 0_I4P, cap_ttris = 0_I4P
   integer(I4P)          :: cap_sm_tri = 0_I4P, cap_sm_tiles = 0_I4P, cap_sm_ttris = 0_I4P
   logical               :: has_dev_frame = .false.
   logical               :: has_dev_smap  = .false.
   real(R4P),    pointer :: rgb_dev(:,:,:)    => null()
   real(R4P),    pointer :: zbuf_dev(:,:)     => null()
   real(R4P),    pointer :: nbuf_dev(:,:,:)   => null()
   real(R4P),    pointer :: abuf_dev(:,:,:)   => null()
   integer(I4P), pointer :: mbuf_dev(:,:)     => null()
   real(R4P),    pointer :: smap_dev(:,:)     => null()
   real(R4P),    pointer :: mat_dev(:,:)      => null() !< `(6, nmat)`: amb, dif, spc, shi, two_sided, opacity.
   real(R4P),    pointer :: mat_col_dev(:,:)  => null() !< `(3, nmat)`: base RGB color.
   real(R4P),    pointer :: mat_clim_dev(:,:) => null() !< `(2, nmat)`: scalar clim `[vmin, vmax]`.
   integer(I4P), pointer :: mat_usesc_dev(:)  => null() !< `(nmat)`: 1 if scalar-colored, else 0.
   real(R4P),    pointer :: mat_lut_dev(:,:,:) => null() !< `(3, 256, nmat)`: 1-based colormap LUT.
   real(R4P),    pointer :: ssao_ang_dev(:)   => null()
   real(R4P),    pointer :: ssao_rad_dev(:)   => null()
   real(R4P),    pointer :: tri_xy_dev(:,:)   => null() !< `(7, cap_tri)`: sx0,sy0,sx1,sy1,sx2,sy2,inv_a.
   real(R4P),    pointer :: tri_attr_dev(:,:) => null() !< `(15, cap_tri)`: iz0..2, n0..2(3), s0..2.
   integer(I4P), pointer :: tri_mid_dev(:)    => null() !< `(cap_tri)`: 1-based material ID.
   integer(I4P), pointer :: toff_dev(:)       => null() !< `(cap_tiles + 1)`: tile bin start offsets.
   integer(I4P), pointer :: ttris_dev(:)      => null() !< `(cap_ttris)`: tile bin triangle indices.
   real(R4P),    pointer :: sm_tri_dev(:,:)   => null() !< `(10, cap_sm_tri)`: u0,v0,u1,v1,u2,v2,d0,d1,d2,inv_a.
   integer(I4P), pointer :: sm_toff_dev(:)    => null() !< `(cap_sm_tiles + 1)`: shadow-map tile offsets.
   integer(I4P), pointer :: sm_ttris_dev(:)   => null() !< `(cap_sm_ttris)`: shadow-map tile tri indices.
   integer(I1P), pointer :: dum_i1_dev(:,:,:) => null() !< 1x1x1 dummy I1P buffer when no volume is active.
   real(R4P),    pointer :: dum_r4_dev(:,:,:) => null() !< 1x1x1 dummy R4P buffer when no volume is active.
   integer(I4P), pointer :: dum_i4_dev(:,:,:) => null() !< 1x1x1 dummy I4P buffer when no volume is active.
   real(R4P),    pointer :: dum_lrgb_dev(:,:) => null() !< `(3, 256)` dummy TF RGB LUT.
   real(R4P),    pointer :: dum_lsig_dev(:)   => null() !< `(256)` dummy TF sigma LUT.
   contains
      procedure, pass(self) :: release !< Free all persistent FUNDAL device buffers.
      final                 :: render3d_gpu_cache_finalize
endtype render3d_gpu_cache

contains
   subroutine render3d_gpu_cache_finalize(self)
   !< Automatic finalizer releasing persistent FUNDAL device buffers on scope exit.
   type(render3d_gpu_cache), intent(inout) :: self

   call self%release()
   endsubroutine render3d_gpu_cache_finalize

   subroutine release(self)
   !< Release all FUNDAL device allocations held in `self`.
   class(render3d_gpu_cache), intent(inout) :: self

   if (associated(self%rgb_dev))       call dev_free(self%rgb_dev, mydev)
   if (associated(self%zbuf_dev))      call dev_free(self%zbuf_dev, mydev)
   if (associated(self%nbuf_dev))      call dev_free(self%nbuf_dev, mydev)
   if (associated(self%abuf_dev))      call dev_free(self%abuf_dev, mydev)
   if (associated(self%mbuf_dev))      call dev_free(self%mbuf_dev, mydev)
   if (associated(self%smap_dev))      call dev_free(self%smap_dev, mydev)
   if (associated(self%mat_dev))       call dev_free(self%mat_dev, mydev)
   if (associated(self%mat_col_dev))   call dev_free(self%mat_col_dev, mydev)
   if (associated(self%mat_clim_dev))  call dev_free(self%mat_clim_dev, mydev)
   if (associated(self%mat_usesc_dev)) call dev_free(self%mat_usesc_dev, mydev)
   if (associated(self%mat_lut_dev))   call dev_free(self%mat_lut_dev, mydev)
   if (associated(self%ssao_ang_dev))  call dev_free(self%ssao_ang_dev, mydev)
   if (associated(self%ssao_rad_dev))  call dev_free(self%ssao_rad_dev, mydev)
   if (associated(self%tri_xy_dev))    call dev_free(self%tri_xy_dev, mydev)
   if (associated(self%tri_attr_dev))  call dev_free(self%tri_attr_dev, mydev)
   if (associated(self%tri_mid_dev))   call dev_free(self%tri_mid_dev, mydev)
   if (associated(self%toff_dev))      call dev_free(self%toff_dev, mydev)
   if (associated(self%ttris_dev))     call dev_free(self%ttris_dev, mydev)
   if (associated(self%sm_tri_dev))    call dev_free(self%sm_tri_dev, mydev)
   if (associated(self%sm_toff_dev))   call dev_free(self%sm_toff_dev, mydev)
   if (associated(self%sm_ttris_dev))  call dev_free(self%sm_ttris_dev, mydev)
   if (associated(self%dum_i1_dev))    call dev_free(self%dum_i1_dev, mydev)
   if (associated(self%dum_r4_dev))    call dev_free(self%dum_r4_dev, mydev)
   if (associated(self%dum_i4_dev))    call dev_free(self%dum_i4_dev, mydev)
   if (associated(self%dum_lrgb_dev))  call dev_free(self%dum_lrgb_dev, mydev)
   if (associated(self%dum_lsig_dev))  call dev_free(self%dum_lsig_dev, mydev)
   self%w = 0_I4P ; self%h = 0_I4P ; self%sm_n = 0_I4P ; self%nmat = 0_I4P
   self%cap_tri = 0_I4P ; self%cap_tiles = 0_I4P ; self%cap_ttris = 0_I4P
   self%cap_sm_tri = 0_I4P ; self%cap_sm_tiles = 0_I4P ; self%cap_sm_ttris = 0_I4P
   self%has_dev_frame = .false.
   self%has_dev_smap  = .false.
   endsubroutine release

   subroutine ensure_gbuffer(cache, w, h, sm_n, nmat, ssao_ang, ssao_rad, ierr)
   !< Ensure G-buffer, shadow-map, material, and SSAO device allocations in `cache` match `(w, h, sm_n, nmat)`.
   type(render3d_gpu_cache), intent(inout)      :: cache
   integer(I4P),             intent(in)         :: w, h, sm_n, nmat
   real(R4P),                intent(in), target :: ssao_ang(12), ssao_rad(12)
   integer(I4P),             intent(out)        :: ierr

   ierr = 0_I4P
   if (cache%w /= w .or. cache%h /= h .or. .not. associated(cache%rgb_dev)) then
      if (associated(cache%rgb_dev))  call dev_free(cache%rgb_dev, mydev)
      if (associated(cache%zbuf_dev)) call dev_free(cache%zbuf_dev, mydev)
      if (associated(cache%nbuf_dev)) call dev_free(cache%nbuf_dev, mydev)
      if (associated(cache%abuf_dev)) call dev_free(cache%abuf_dev, mydev)
      if (associated(cache%mbuf_dev)) call dev_free(cache%mbuf_dev, mydev)
      call dev_alloc(fptr_dev=cache%rgb_dev,  ubounds=[3_I4P, w, h], ierr=ierr, label='r3d_rgb')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
      call dev_alloc(fptr_dev=cache%zbuf_dev, ubounds=[w, h],        ierr=ierr, label='r3d_zbuf')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
      call dev_alloc(fptr_dev=cache%nbuf_dev, ubounds=[3_I4P, w, h], ierr=ierr, label='r3d_nbuf')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
      call dev_alloc(fptr_dev=cache%abuf_dev, ubounds=[3_I4P, w, h], ierr=ierr, label='r3d_abuf')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
      call dev_alloc(fptr_dev=cache%mbuf_dev, ubounds=[w, h],        ierr=ierr, label='r3d_mbuf')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
      cache%w = w ; cache%h = h
      cache%has_dev_frame = .false.
   endif
   if (cache%sm_n /= sm_n .or. .not. associated(cache%smap_dev)) then
      if (associated(cache%smap_dev)) call dev_free(cache%smap_dev, mydev)
      call dev_alloc(fptr_dev=cache%smap_dev, ubounds=[sm_n, sm_n], ierr=ierr, label='r3d_smap')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
      cache%sm_n = sm_n
      cache%has_dev_smap = .false.
   endif
   if (cache%nmat /= nmat .or. .not. associated(cache%mat_dev)) then
      if (associated(cache%mat_dev))       call dev_free(cache%mat_dev, mydev)
      if (associated(cache%mat_col_dev))   call dev_free(cache%mat_col_dev, mydev)
      if (associated(cache%mat_clim_dev))  call dev_free(cache%mat_clim_dev, mydev)
      if (associated(cache%mat_usesc_dev)) call dev_free(cache%mat_usesc_dev, mydev)
      if (associated(cache%mat_lut_dev))   call dev_free(cache%mat_lut_dev, mydev)
      call dev_alloc(fptr_dev=cache%mat_dev,       ubounds=[6_I4P, nmat],          ierr=ierr, label='r3d_mat')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
      call dev_alloc(fptr_dev=cache%mat_col_dev,   ubounds=[3_I4P, nmat],          ierr=ierr, label='r3d_mat_col')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
      call dev_alloc(fptr_dev=cache%mat_clim_dev,  ubounds=[2_I4P, nmat],          ierr=ierr, label='r3d_mat_clim')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
      call dev_alloc(fptr_dev=cache%mat_usesc_dev, ubounds=[nmat],                 ierr=ierr, label='r3d_mat_usesc')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
      call dev_alloc(fptr_dev=cache%mat_lut_dev,   ubounds=[3_I4P, 256_I4P, nmat], ierr=ierr, label='r3d_mat_lut')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
      cache%nmat = nmat
   endif
   if (.not. associated(cache%ssao_ang_dev)) then
      call dev_alloc(fptr_dev=cache%ssao_ang_dev, ubounds=[12_I4P], ierr=ierr, label='r3d_ssao_ang')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
      call dev_alloc(fptr_dev=cache%ssao_rad_dev, ubounds=[12_I4P], ierr=ierr, label='r3d_ssao_rad')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
      call dev_memcpy_to_device(dst=cache%ssao_ang_dev, src=ssao_ang, ierr=ierr)
      call dev_memcpy_to_device(dst=cache%ssao_rad_dev, src=ssao_rad, ierr=ierr)
   endif
   endsubroutine ensure_gbuffer

   subroutine ensure_tri_buffers(cache, ntri, ntiles, n_ttris, ierr)
   !< Ensure device projected-triangle & tile-bin buffers have at least `(ntri, ntiles, n_ttris)` capacity.
   type(render3d_gpu_cache), intent(inout) :: cache
   integer(I4P),             intent(in)    :: ntri, ntiles, n_ttris
   integer(I4P),             intent(out)   :: ierr
   integer(I4P)                            :: n_req

   ierr = 0_I4P
   n_req = max(ntri, 1_I4P)
   if (cache%cap_tri < n_req .or. .not. associated(cache%tri_xy_dev)) then
      if (associated(cache%tri_xy_dev))   call dev_free(cache%tri_xy_dev, mydev)
      if (associated(cache%tri_attr_dev)) call dev_free(cache%tri_attr_dev, mydev)
      if (associated(cache%tri_mid_dev))  call dev_free(cache%tri_mid_dev, mydev)
      call dev_alloc(fptr_dev=cache%tri_xy_dev,   ubounds=[7_I4P, n_req],  ierr=ierr, label='r3d_tri_xy')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
      call dev_alloc(fptr_dev=cache%tri_attr_dev, ubounds=[15_I4P, n_req], ierr=ierr, label='r3d_tri_attr')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
      call dev_alloc(fptr_dev=cache%tri_mid_dev,  ubounds=[n_req],         ierr=ierr, label='r3d_tri_mid')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
      cache%cap_tri = n_req
   endif
   n_req = max(ntiles, 1_I4P)
   if (cache%cap_tiles < n_req .or. .not. associated(cache%toff_dev)) then
      if (associated(cache%toff_dev)) call dev_free(cache%toff_dev, mydev)
      call dev_alloc(fptr_dev=cache%toff_dev, ubounds=[n_req + 1_I4P], ierr=ierr, label='r3d_toff')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
      cache%cap_tiles = n_req
   endif
   n_req = max(n_ttris, 1_I4P)
   if (cache%cap_ttris < n_req .or. .not. associated(cache%ttris_dev)) then
      if (associated(cache%ttris_dev)) call dev_free(cache%ttris_dev, mydev)
      call dev_alloc(fptr_dev=cache%ttris_dev, ubounds=[n_req], ierr=ierr, label='r3d_ttris')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
      cache%cap_ttris = n_req
   endif
   endsubroutine ensure_tri_buffers

   subroutine ensure_sm_buffers(cache, sm_ntri, sm_ntiles, sm_n_ttris, ierr)
   !< Ensure device shadow-map triangle & tile-bin buffers have sufficient capacity.
   type(render3d_gpu_cache), intent(inout) :: cache
   integer(I4P),             intent(in)    :: sm_ntri, sm_ntiles, sm_n_ttris
   integer(I4P),             intent(out)   :: ierr
   integer(I4P)                            :: n_req

   ierr = 0_I4P
   n_req = max(sm_ntri, 1_I4P)
   if (cache%cap_sm_tri < n_req .or. .not. associated(cache%sm_tri_dev)) then
      if (associated(cache%sm_tri_dev)) call dev_free(cache%sm_tri_dev, mydev)
      call dev_alloc(fptr_dev=cache%sm_tri_dev, ubounds=[10_I4P, n_req], ierr=ierr, label='r3d_sm_tri')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
      cache%cap_sm_tri = n_req
   endif
   n_req = max(sm_ntiles, 1_I4P)
   if (cache%cap_sm_tiles < n_req .or. .not. associated(cache%sm_toff_dev)) then
      if (associated(cache%sm_toff_dev)) call dev_free(cache%sm_toff_dev, mydev)
      call dev_alloc(fptr_dev=cache%sm_toff_dev, ubounds=[n_req + 1_I4P], ierr=ierr, label='r3d_sm_toff')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
      cache%cap_sm_tiles = n_req
   endif
   n_req = max(sm_n_ttris, 1_I4P)
   if (cache%cap_sm_ttris < n_req .or. .not. associated(cache%sm_ttris_dev)) then
      if (associated(cache%sm_ttris_dev)) call dev_free(cache%sm_ttris_dev, mydev)
      call dev_alloc(fptr_dev=cache%sm_ttris_dev, ubounds=[n_req], ierr=ierr, label='r3d_sm_ttris')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
      cache%cap_sm_ttris = n_req
   endif
   endsubroutine ensure_sm_buffers

   subroutine render_opaque_gpu(cache, w, h, tile_sz, ntx, ntiles, ntri, n_ttris, nmat, bg, &
                                tri_xy, tri_attr, tri_mid, toff, ttris, &
                                mat_props, mat_col, mat_clim, mat_usesc, mat_lut, &
                                need_smap, sm_n, sm_tile_sz, sm_ntx, sm_ntiles, sm_ntri, sm_n_ttris, sm_tri, sm_toff, sm_ttris, &
                                copy_smap_host, smap_host, &
                                ssao_ang, ssao_rad, do_ssao, ao_rad, ssao_strength, fy_p, sc_o, inv_fy, inv_so, &
                                hw, hh, is_ortho, lkey, lfill, lrim, do_shad, shadow_bias, shadow_strength, &
                                lr_w, lu_w, lf_w, sm_umin, sm_vmin, sm_inv_s, sm_tex_w, sm_diag, cpos, cr, cu, cf, &
                                rgb, zbuf, ran_on_gpu)
   !< End-to-end GPU opaque rendering: rasterize tile lists into device-resident G-buffer, optionally rasterize
   !< shadow map on device, run deferred Blinn-Phong + SSAO + 3x3 PCF shading on device, and copy `rgb`/`zbuf` back.
   type(render3d_gpu_cache), intent(inout)         :: cache
   integer(I4P),             intent(in)            :: w, h, tile_sz, ntx, ntiles, ntri, n_ttris, nmat
   real(R4P),                intent(in)            :: bg(3)
   real(R4P),                intent(in),    target :: tri_xy(7, ntri), tri_attr(15, ntri)
   integer(I4P),             intent(in),    target :: tri_mid(ntri), toff(ntiles + 1_I4P), ttris(max(n_ttris, 1_I4P))
   real(R4P),                intent(in),    target :: mat_props(6, nmat), mat_col(3, nmat), mat_clim(2, nmat)
   integer(I4P),             intent(in),    target :: mat_usesc(nmat)
   real(R4P),                intent(in),    target :: mat_lut(3, 256_I4P, nmat)
   logical,                  intent(in)            :: need_smap, copy_smap_host
   integer(I4P),             intent(in)            :: sm_n, sm_tile_sz, sm_ntx, sm_ntiles, sm_ntri, sm_n_ttris
   real(R4P),                intent(in),    target :: sm_tri(10, max(sm_ntri, 1_I4P))
   integer(I4P),             intent(in),    target :: sm_toff(max(sm_ntiles, 1_I4P) + 1_I4P), sm_ttris(max(sm_n_ttris, 1_I4P))
   real(R4P),                intent(inout), target :: smap_host(sm_n, sm_n)
   real(R4P),                intent(in),    target :: ssao_ang(12), ssao_rad(12)
   logical,                  intent(in)            :: do_ssao, is_ortho, do_shad
   real(R4P),                intent(in)            :: ao_rad, ssao_strength, fy_p, sc_o, inv_fy, inv_so, hw, hh
   real(R4P),                intent(in)            :: lkey(3), lfill(3), lrim(3)
   real(R4P),                intent(in)            :: shadow_bias, shadow_strength
   real(R4P),                intent(in)            :: lr_w(3), lu_w(3), lf_w(3)
   real(R4P),                intent(in)            :: sm_umin, sm_vmin, sm_inv_s, sm_tex_w, sm_diag
   real(R4P),                intent(in)            :: cpos(3), cr(3), cu(3), cf(3)
   real(R4P),                intent(inout), target :: rgb(3, w, h), zbuf(w, h)
   logical,                  intent(out)           :: ran_on_gpu
   integer(I4P)                                    :: ierr, sm_n_eff
   logical                                         :: do_sm_gpu

   ran_on_gpu = .false.
   if (.not. gpu_is_available() .or. nmat < 1_I4P .or. ntri < 1_I4P) return
   call gpu_init()

   do_sm_gpu = need_smap .and. sm_ntri > 0_I4P .and. sm_n >= 1_I4P
   sm_n_eff = merge(sm_n, 1_I4P, do_sm_gpu)

   call ensure_gbuffer(cache, w, h, sm_n_eff, nmat, ssao_ang, ssao_rad, ierr)
   if (ierr /= 0_I4P) return
   call ensure_tri_buffers(cache, ntri, ntiles, n_ttris, ierr)
   if (ierr /= 0_I4P) return

   call dev_memcpy_to_device(dst=cache%tri_xy_dev(1:7, 1:ntri),    src=tri_xy,   ierr=ierr)
   call dev_memcpy_to_device(dst=cache%tri_attr_dev(1:15, 1:ntri), src=tri_attr, ierr=ierr)
   call dev_memcpy_to_device(dst=cache%tri_mid_dev(1:ntri),        src=tri_mid,  ierr=ierr)
   call dev_memcpy_to_device(dst=cache%toff_dev(1:ntiles + 1_I4P), src=toff,     ierr=ierr)
   if (n_ttris > 0_I4P) call dev_memcpy_to_device(dst=cache%ttris_dev(1:n_ttris), src=ttris(1:n_ttris), ierr=ierr)
   call dev_memcpy_to_device(dst=cache%mat_dev,       src=mat_props, ierr=ierr)
   call dev_memcpy_to_device(dst=cache%mat_col_dev,   src=mat_col,   ierr=ierr)
   call dev_memcpy_to_device(dst=cache%mat_clim_dev,  src=mat_clim,  ierr=ierr)
   call dev_memcpy_to_device(dst=cache%mat_usesc_dev, src=mat_usesc, ierr=ierr)
   call dev_memcpy_to_device(dst=cache%mat_lut_dev,   src=mat_lut,   ierr=ierr)

   call rasterize_tiles_dev(w, h, tile_sz, ntx, cache%cap_tri, cache%cap_tiles, cache%cap_ttris, nmat, &
                            bg(1), bg(2), bg(3), merge(1_I4P, 0_I4P, is_ortho), &
                            cache%tri_xy_dev, cache%tri_attr_dev, cache%tri_mid_dev, cache%toff_dev, cache%ttris_dev, &
                            cache%mat_col_dev, cache%mat_clim_dev, cache%mat_usesc_dev, cache%mat_lut_dev, &
                            cache%rgb_dev, cache%zbuf_dev, cache%nbuf_dev, cache%abuf_dev, cache%mbuf_dev)

   cache%has_dev_smap = .false.
   if (do_sm_gpu) then
      call ensure_sm_buffers(cache, sm_ntri, sm_ntiles, sm_n_ttris, ierr)
      if (ierr /= 0_I4P) return
      call dev_memcpy_to_device(dst=cache%sm_tri_dev(1:10, 1:sm_ntri),       src=sm_tri(1:10, 1:sm_ntri),       ierr=ierr)
      call dev_memcpy_to_device(dst=cache%sm_toff_dev(1:sm_ntiles + 1_I4P),  src=sm_toff(1:sm_ntiles + 1_I4P),  ierr=ierr)
      if (sm_n_ttris > 0_I4P) then
         call dev_memcpy_to_device(dst=cache%sm_ttris_dev(1:sm_n_ttris), src=sm_ttris(1:sm_n_ttris), ierr=ierr)
      endif
      call rasterize_shadow_map_dev(sm_n_eff, sm_tile_sz, sm_ntx, cache%cap_sm_tri, cache%cap_sm_tiles, cache%cap_sm_ttris, &
                                    cache%sm_tri_dev, cache%sm_toff_dev, cache%sm_ttris_dev, cache%smap_dev)
      cache%has_dev_smap = .true.
   endif

   call shade_deferred_dev(w, h, nmat, sm_n_eff, cache%rgb_dev, cache%zbuf_dev, cache%nbuf_dev, cache%abuf_dev, &
                           cache%mbuf_dev, cache%smap_dev, cache%mat_dev, cache%ssao_ang_dev, cache%ssao_rad_dev, &
                           merge(1_I4P, 0_I4P, do_ssao), ao_rad, ssao_strength, fy_p, sc_o, inv_fy, inv_so, &
                           hw, hh, merge(1_I4P, 0_I4P, is_ortho), &
                           lkey(1), lkey(2), lkey(3), lfill(1), lfill(2), lfill(3), lrim(1), lrim(2), lrim(3), &
                           merge(1_I4P, 0_I4P, do_shad .and. do_sm_gpu), shadow_bias, shadow_strength, &
                           lr_w(1), lr_w(2), lr_w(3), lu_w(1), lu_w(2), lu_w(3), lf_w(1), lf_w(2), lf_w(3), &
                           sm_umin, sm_vmin, sm_inv_s, sm_tex_w, sm_diag, &
                           cpos(1), cpos(2), cpos(3), cr(1), cr(2), cr(3), cu(1), cu(2), cu(3), cf(1), cf(2), cf(3))
   call gpu_sync()
   call dev_memcpy_from_device(dst=rgb,  src=cache%rgb_dev,  ierr=ierr)
   call dev_memcpy_from_device(dst=zbuf, src=cache%zbuf_dev, ierr=ierr)
   if (copy_smap_host .and. do_sm_gpu) call dev_memcpy_from_device(dst=smap_host, src=cache%smap_dev, ierr=ierr)
   cache%has_dev_frame = .true.
   ran_on_gpu = .true.
   endsubroutine render_opaque_gpu

   subroutine shade_deferred_gpu(cache, w, h, nmat, sm_n, rgb, zbuf, nbuf, abuf, mbuf, smap, mat_props, &
                                 ssao_ang, ssao_rad, do_ssao, ao_rad, ssao_strength, fy_p, sc_o, inv_fy, inv_so, &
                                 hw, hh, is_ortho, lkey, lfill, lrim, do_shad, shadow_bias, shadow_strength, &
                                 lr_w, lu_w, lf_w, sm_umin, sm_vmin, sm_inv_s, sm_tex_w, sm_diag, cpos, cr, cu, cf, &
                                 ran_on_gpu)
   !< Upload host G-buffer to persistent FUNDAL cache, run `shade_deferred_dev` on GPU, and copy `rgb` back to host.
   type(render3d_gpu_cache), intent(inout)         :: cache
   integer(I4P),             intent(in)            :: w, h, nmat, sm_n
   real(R4P),                intent(inout), target :: rgb(3, w, h)
   real(R4P),                intent(in),    target :: zbuf(w, h), nbuf(3, w, h), abuf(3, w, h), smap(sm_n, sm_n)
   integer(I4P),             intent(in),    target :: mbuf(w, h)
   real(R4P),                intent(in),    target :: mat_props(6, nmat), ssao_ang(12), ssao_rad(12)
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
   call ensure_gbuffer(cache, w, h, sm_n, nmat, ssao_ang, ssao_rad, ierr)
   if (ierr /= 0_I4P) return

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
   cache%has_dev_frame = .true.
   ran_on_gpu = .true.
   endsubroutine shade_deferred_gpu

   subroutine rasterize_tiles_dev(w, h, tile_sz, ntx, cap_tri, cap_tiles, cap_ttris, nmat, bg1, bg2, bg3, is_ortho_i, &
                                  tri_xy_dev, tri_attr_dev, tri_mid_dev, toff_dev, ttris_dev, &
                                  mat_col_dev, mat_clim_dev, mat_usesc_dev, mat_lut_dev, &
                                  rgb_dev, zbuf_dev, nbuf_dev, abuf_dev, mbuf_dev)
   !< FUNDAL device kernel: zero-atomic pixel-parallel tile traversal populating the opaque FP32 G-buffer.
   integer(I4P), intent(in)    :: w, h, tile_sz, ntx, cap_tri, cap_tiles, cap_ttris, nmat, is_ortho_i
   real(R4P),    intent(in)    :: bg1, bg2, bg3
   real(R4P),    intent(in)    :: tri_xy_dev(7, cap_tri), tri_attr_dev(15, cap_tri)
   integer(I4P), intent(in)    :: tri_mid_dev(cap_tri), toff_dev(cap_tiles + 1_I4P), ttris_dev(cap_ttris)
   real(R4P),    intent(in)    :: mat_col_dev(3, nmat), mat_clim_dev(2, nmat), mat_lut_dev(3, 256_I4P, nmat)
   integer(I4P), intent(in)    :: mat_usesc_dev(nmat)
   real(R4P),    intent(inout) :: rgb_dev(3, w, h), zbuf_dev(w, h), nbuf_dev(3, w, h), abuf_dev(3, w, h)
   integer(I4P), intent(inout) :: mbuf_dev(w, h)

   integer(I4P) :: px, py, tx, ty, tid, t0, t1, k, t_idx, mid, lut_i, tm
   real(R4P)    :: px_c, py_c, sx0, sy0, sx1, sy1, sx2, sy2, inv_a
   real(R4P)    :: w0, w1, w2, iz, zv, tz, nxv, nyv, nzv, nrm, sc, fidx
   real(R4P)    :: tn1, tn2, tn3, ta1, ta2, ta3

   !$acc parallel loop independent gang vector collapse(2) &
   !$acc DEVICEVAR(tri_xy_dev, tri_attr_dev, tri_mid_dev, toff_dev, ttris_dev, &
   !$acc           mat_col_dev, mat_clim_dev, mat_usesc_dev, mat_lut_dev, &
   !$acc           rgb_dev, zbuf_dev, nbuf_dev, abuf_dev, mbuf_dev)
   !$omp OMPLOOP collapse(2) &
   !$omp private(tx, ty, tid, t0, t1, k, t_idx, mid, lut_i, tm, &
   !$omp         px_c, py_c, sx0, sy0, sx1, sy1, sx2, sy2, inv_a, &
   !$omp         w0, w1, w2, iz, zv, tz, nxv, nyv, nzv, nrm, sc, fidx, tn1, tn2, tn3, ta1, ta2, ta3) &
   !$omp DEVICEPTR(tri_xy_dev, tri_attr_dev, tri_mid_dev, toff_dev, ttris_dev, &
   !$omp           mat_col_dev, mat_clim_dev, mat_usesc_dev, mat_lut_dev, &
   !$omp           rgb_dev, zbuf_dev, nbuf_dev, abuf_dev, mbuf_dev)
   do py = 1_I4P, h
      do px = 1_I4P, w
         rgb_dev(1, px, py) = bg1
         rgb_dev(2, px, py) = bg2
         rgb_dev(3, px, py) = bg3
         tx = (px - 1_I4P) / tile_sz + 1_I4P
         ty = (py - 1_I4P) / tile_sz + 1_I4P
         tid = (ty - 1_I4P) * ntx + tx
         t0 = toff_dev(tid)
         t1 = toff_dev(tid + 1_I4P) - 1_I4P

         tz = Z_INF ; tm = 0_I4P
         tn1 = 0.0_R4P ; tn2 = 0.0_R4P ; tn3 = -1.0_R4P
         ta1 = bg1     ; ta2 = bg2     ; ta3 = bg3
         px_c = real(px, R4P) - 0.5_R4P
         py_c = real(py, R4P) - 0.5_R4P

         do k = t0, t1
            t_idx = ttris_dev(k)
            sx0 = tri_xy_dev(1, t_idx) ; sy0 = tri_xy_dev(2, t_idx)
            sx1 = tri_xy_dev(3, t_idx) ; sy1 = tri_xy_dev(4, t_idx)
            sx2 = tri_xy_dev(5, t_idx) ; sy2 = tri_xy_dev(6, t_idx)

            w0 = (sx2 - sx1) * (py_c - sy1) - (sy2 - sy1) * (px_c - sx1)
            if (w0 < 0.0_R4P) cycle
            w1 = (sx0 - sx2) * (py_c - sy2) - (sy0 - sy2) * (px_c - sx2)
            if (w1 < 0.0_R4P) cycle
            w2 = (sx1 - sx0) * (py_c - sy0) - (sy1 - sy0) * (px_c - sx0)
            if (w2 < 0.0_R4P) cycle

            inv_a = tri_xy_dev(7, t_idx)
            w0 = w0 * inv_a ; w1 = w1 * inv_a ; w2 = w2 * inv_a
            if (is_ortho_i /= 0_I4P) then
               zv = w0 * tri_attr_dev(1, t_idx) + w1 * tri_attr_dev(2, t_idx) + w2 * tri_attr_dev(3, t_idx)
            else
               iz = w0 * tri_attr_dev(1, t_idx) + w1 * tri_attr_dev(2, t_idx) + w2 * tri_attr_dev(3, t_idx)
               if (iz <= 1.0e-20_R4P) cycle
               zv = 1.0_R4P / iz
            endif
            if (zv >= tz) cycle

            tz = zv
            mid = tri_mid_dev(t_idx)
            tm = mid
            if (is_ortho_i /= 0_I4P) then
               nxv = w0 * tri_attr_dev(4, t_idx) + w1 * tri_attr_dev(7, t_idx) + w2 * tri_attr_dev(10, t_idx)
               nyv = w0 * tri_attr_dev(5, t_idx) + w1 * tri_attr_dev(8, t_idx) + w2 * tri_attr_dev(11, t_idx)
               nzv = w0 * tri_attr_dev(6, t_idx) + w1 * tri_attr_dev(9, t_idx) + w2 * tri_attr_dev(12, t_idx)
            else
               nxv = (w0 * tri_attr_dev(4, t_idx) + w1 * tri_attr_dev(7, t_idx) + w2 * tri_attr_dev(10, t_idx)) * zv
               nyv = (w0 * tri_attr_dev(5, t_idx) + w1 * tri_attr_dev(8, t_idx) + w2 * tri_attr_dev(11, t_idx)) * zv
               nzv = (w0 * tri_attr_dev(6, t_idx) + w1 * tri_attr_dev(9, t_idx) + w2 * tri_attr_dev(12, t_idx)) * zv
            endif
            nrm = sqrt(nxv * nxv + nyv * nyv + nzv * nzv)
            if (nrm > 1.0e-20_R4P) then
               tn1 = nxv / nrm ; tn2 = nyv / nrm ; tn3 = nzv / nrm
            else
               tn1 = 0.0_R4P ; tn2 = 0.0_R4P ; tn3 = -1.0_R4P
            endif
            if (mat_usesc_dev(mid) /= 0_I4P) then
               if (is_ortho_i /= 0_I4P) then
                  sc = w0 * tri_attr_dev(13, t_idx) + w1 * tri_attr_dev(14, t_idx) + w2 * tri_attr_dev(15, t_idx)
               else
                  sc = (w0 * tri_attr_dev(13, t_idx) + w1 * tri_attr_dev(14, t_idx) + w2 * tri_attr_dev(15, t_idx)) * zv
               endif
               fidx = (sc - mat_clim_dev(1, mid)) / max(mat_clim_dev(2, mid) - mat_clim_dev(1, mid), 1.0e-20_R4P)
               lut_i = min(255_I4P, max(0_I4P, nint(255.0_R4P * min(1.0_R4P, max(0.0_R4P, fidx)), I4P))) + 1_I4P
               ta1 = mat_lut_dev(1, lut_i, mid)
               ta2 = mat_lut_dev(2, lut_i, mid)
               ta3 = mat_lut_dev(3, lut_i, mid)
            else
               ta1 = mat_col_dev(1, mid)
               ta2 = mat_col_dev(2, mid)
               ta3 = mat_col_dev(3, mid)
            endif
         enddo

         zbuf_dev(px, py) = tz
         mbuf_dev(px, py) = tm
         if (tm > 0_I4P) then
            nbuf_dev(1, px, py) = tn1 ; nbuf_dev(2, px, py) = tn2 ; nbuf_dev(3, px, py) = tn3
            abuf_dev(1, px, py) = ta1 ; abuf_dev(2, px, py) = ta2 ; abuf_dev(3, px, py) = ta3
         endif
      enddo
   enddo
   endsubroutine rasterize_tiles_dev

   subroutine rasterize_shadow_map_dev(sm_n, sm_tile_sz, sm_ntx, cap_sm_tri, cap_sm_tiles, cap_sm_ttris, &
                                       sm_tri_dev, sm_toff_dev, sm_ttris_dev, smap_dev)
   !< FUNDAL device kernel: zero-atomic pixel-parallel tile traversal populating the FP32 shadow depth map.
   integer(I4P), intent(in)    :: sm_n, sm_tile_sz, sm_ntx, cap_sm_tri, cap_sm_tiles, cap_sm_ttris
   real(R4P),    intent(in)    :: sm_tri_dev(10, cap_sm_tri)
   integer(I4P), intent(in)    :: sm_toff_dev(cap_sm_tiles + 1_I4P), sm_ttris_dev(cap_sm_ttris)
   real(R4P),    intent(inout) :: smap_dev(sm_n, sm_n)

   integer(I4P) :: px, py, tx, ty, tid, t0, t1, k, idx
   real(R4P)    :: px_c, py_c, sx0, sy0, sx1, sy1, sx2, sy2, dd0, dd1, dd2, inv_a
   real(R4P)    :: w0, w1, w2, dv, tz

   !$acc parallel loop independent gang vector collapse(2) &
   !$acc DEVICEVAR(sm_tri_dev, sm_toff_dev, sm_ttris_dev, smap_dev)
   !$omp OMPLOOP collapse(2) &
   !$omp private(tx, ty, tid, t0, t1, k, idx, &
   !$omp         px_c, py_c, sx0, sy0, sx1, sy1, sx2, sy2, dd0, dd1, dd2, inv_a, w0, w1, w2, dv, tz) &
   !$omp DEVICEPTR(sm_tri_dev, sm_toff_dev, sm_ttris_dev, smap_dev)
   do py = 1_I4P, sm_n
      do px = 1_I4P, sm_n
         tx = (px - 1_I4P) / sm_tile_sz + 1_I4P
         ty = (py - 1_I4P) / sm_tile_sz + 1_I4P
         tid = (ty - 1_I4P) * sm_ntx + tx
         t0 = sm_toff_dev(tid)
         t1 = sm_toff_dev(tid + 1_I4P) - 1_I4P
         tz = Z_INF
         px_c = real(px, R4P) - 0.5_R4P
         py_c = real(py, R4P) - 0.5_R4P

         do k = t0, t1
            idx = sm_ttris_dev(k)
            sx0 = sm_tri_dev(1, idx) ; sy0 = sm_tri_dev(2, idx)
            sx1 = sm_tri_dev(3, idx) ; sy1 = sm_tri_dev(4, idx)
            sx2 = sm_tri_dev(5, idx) ; sy2 = sm_tri_dev(6, idx)

            w0 = (sx2 - sx1) * (py_c - sy1) - (sy2 - sy1) * (px_c - sx1)
            if (w0 < 0.0_R4P) cycle
            w1 = (sx0 - sx2) * (py_c - sy2) - (sy0 - sy2) * (px_c - sx2)
            if (w1 < 0.0_R4P) cycle
            w2 = (sx1 - sx0) * (py_c - sy0) - (sy1 - sy0) * (px_c - sx0)
            if (w2 < 0.0_R4P) cycle

            dd0 = sm_tri_dev(7, idx) ; dd1 = sm_tri_dev(8, idx) ; dd2 = sm_tri_dev(9, idx)
            inv_a = sm_tri_dev(10, idx)
            dv = (w0 * dd0 + w1 * dd1 + w2 * dd2) * inv_a
            if (dv < tz) tz = dv
         enddo

         smap_dev(px, py) = tz
      enddo
   enddo
   endsubroutine rasterize_shadow_map_dev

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
   real(R4P),    intent(in)    :: smap_dev(sm_n, sm_n), mat_dev(6, nmat)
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

   subroutine ensure_dummy_vol(cache, ierr)
   !< Ensure 1-element dummy device arrays exist for translucent-only GPU launches (no active volume).
   type(render3d_gpu_cache), intent(inout) :: cache
   integer(I4P),             intent(out)   :: ierr

   ierr = 0_I4P
   if (.not. associated(cache%dum_i1_dev)) then
      call dev_alloc(fptr_dev=cache%dum_i1_dev, ubounds=[1_I4P, 1_I4P, 1_I4P], ierr=ierr, label='r3d_dum_i1')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
   endif
   if (.not. associated(cache%dum_r4_dev)) then
      call dev_alloc(fptr_dev=cache%dum_r4_dev, ubounds=[1_I4P, 1_I4P, 1_I4P], ierr=ierr, label='r3d_dum_r4')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
   endif
   if (.not. associated(cache%dum_i4_dev)) then
      call dev_alloc(fptr_dev=cache%dum_i4_dev, ubounds=[1_I4P, 1_I4P, 1_I4P], ierr=ierr, label='r3d_dum_i4')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
   endif
   if (.not. associated(cache%dum_lrgb_dev)) then
      call dev_alloc(fptr_dev=cache%dum_lrgb_dev, ubounds=[3_I4P, 256_I4P], ierr=ierr, label='r3d_dum_lrgb')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
   endif
   if (.not. associated(cache%dum_lsig_dev)) then
      call dev_alloc(fptr_dev=cache%dum_lsig_dev, ubounds=[256_I4P], ierr=ierr, label='r3d_dum_lsig')
      if (ierr /= 0_I4P) then ; call cache%release() ; return ; endif
   endif
   endsubroutine ensure_dummy_vol

   subroutine render_translucent_gpu(cache, w, h, tile_sz, ntx, ntiles, ntri, n_ttris, nmat, &
                                     tri_xy, tri_attr, tri_mid, toff, ttris, &
                                     mat_props, mat_col, mat_clim, mat_usesc, mat_lut, &
                                     is_ortho, inv_fy, inv_so, hw, hh, zn, lkey, lfill, lrim, &
                                     cpos, cr, cu, cf, lkey_w, do_vol, &
                                     nx, ny, nz, nu_x, nu_y, nu_z, nv_x, nv_y, nv_z, &
                                     nbx, nby, nbz, nbow_x, nbow_y, nbow_z, tlx, tly, tlz, &
                                     u8_dev, v32_dev, brick_max_dev, bow_dev, t_light_dev, lut_rgb_dev, lut_sigma_dev, &
                                     use_fp32, v_min, v_inv_span, vlo, vhi, vsp, inv_sp, bsw, min_vis, step_w, &
                                     do_shade, do_jit, do_cut, cut_bow, cut_a1, cut_a2, cam_az, cos_cut, &
                                     v_amb, v_dif, v_spc, v_shi, vol_shad, vol_sh_str, scat_g, &
                                     rgb, zbuf, ran_on_gpu)
   !< Upload translucent tile lists, run GPU K-buffer (`K = 8`) + optional inline FP32/`u8` volume raycasting over
   !< device-resident `(rgb_dev, zbuf_dev)`, and copy composited `rgb` back to host.
   type(render3d_gpu_cache), intent(inout)         :: cache
   integer(I4P),             intent(in)            :: w, h, tile_sz, ntx, ntiles, ntri, n_ttris, nmat
   real(R4P),                intent(in),    target :: tri_xy(7, ntri), tri_attr(15, ntri)
   integer(I4P),             intent(in),    target :: tri_mid(ntri), toff(ntiles + 1_I4P), ttris(max(n_ttris, 1_I4P))
   real(R4P),                intent(in),    target :: mat_props(6, nmat), mat_col(3, nmat), mat_clim(2, nmat)
   integer(I4P),             intent(in),    target :: mat_usesc(nmat)
   real(R4P),                intent(in),    target :: mat_lut(3, 256_I4P, nmat)
   logical,                  intent(in)            :: is_ortho, do_vol
   real(R4P),                intent(in)            :: inv_fy, inv_so, hw, hh, zn
   real(R4P),                intent(in)            :: lkey(3), lfill(3), lrim(3)
   real(R4P),                intent(in)            :: cpos(3), cr(3), cu(3), cf(3), lkey_w(3)
   integer(I4P),             intent(in)            :: nx, ny, nz, nu_x, nu_y, nu_z, nv_x, nv_y, nv_z
   integer(I4P),             intent(in)            :: nbx, nby, nbz, nbow_x, nbow_y, nbow_z, tlx, tly, tlz
   integer(I1P),             pointer, intent(in)   :: u8_dev(:,:,:), bow_dev(:,:,:)
   real(R4P),                pointer, intent(in)   :: v32_dev(:,:,:), t_light_dev(:,:,:), lut_rgb_dev(:,:), lut_sigma_dev(:)
   integer(I4P),             pointer, intent(in)   :: brick_max_dev(:,:,:)
   logical,                  intent(in)            :: use_fp32, do_shade, do_jit, do_cut, cut_bow, vol_shad
   real(R4P),                intent(in)            :: v_min, v_inv_span, vlo(3), vhi(3), vsp(3), inv_sp(3), bsw(3), step_w
   integer(I4P),             intent(in)            :: min_vis, cut_a1, cut_a2
   real(R4P),                intent(in)            :: cam_az(2), cos_cut, v_amb, v_dif, v_spc, v_shi, vol_sh_str, scat_g
   real(R4P),                intent(inout), target :: rgb(3, w, h)
   real(R4P),                intent(in),    target :: zbuf(w, h)
   logical,                  intent(out)           :: ran_on_gpu
   real(R4P),                target                :: dum_ang(12), dum_rad(12)
   integer(I4P)                                    :: ierr, sm_n_eff
   logical                                         :: need_frame_h2d

   ran_on_gpu = .false.
   if (.not. gpu_is_available() .or. nmat < 1_I4P .or. ntri < 1_I4P) return
   call gpu_init()

   need_frame_h2d = (.not. cache%has_dev_frame) .or. (cache%w /= w) .or. (cache%h /= h)
   sm_n_eff = max(cache%sm_n, 1_I4P)
   dum_ang = 0.0_R4P ; dum_rad = 0.5_R4P
   call ensure_gbuffer(cache, w, h, sm_n_eff, nmat, dum_ang, dum_rad, ierr)
   if (ierr /= 0_I4P) return
   call ensure_tri_buffers(cache, ntri, ntiles, n_ttris, ierr)
   if (ierr /= 0_I4P) return
   if (.not. do_vol) then
      call ensure_dummy_vol(cache, ierr)
      if (ierr /= 0_I4P) return
   endif

   if (need_frame_h2d) then
      call dev_memcpy_to_device(dst=cache%rgb_dev,  src=rgb,  ierr=ierr)
      call dev_memcpy_to_device(dst=cache%zbuf_dev, src=zbuf, ierr=ierr)
   endif
   call dev_memcpy_to_device(dst=cache%tri_xy_dev(1:7, 1:ntri),    src=tri_xy,    ierr=ierr)
   call dev_memcpy_to_device(dst=cache%tri_attr_dev(1:15, 1:ntri), src=tri_attr,  ierr=ierr)
   call dev_memcpy_to_device(dst=cache%tri_mid_dev(1:ntri),        src=tri_mid,   ierr=ierr)
   call dev_memcpy_to_device(dst=cache%toff_dev(1:ntiles + 1_I4P), src=toff,      ierr=ierr)
   if (n_ttris > 0_I4P) call dev_memcpy_to_device(dst=cache%ttris_dev(1:n_ttris), src=ttris(1:n_ttris), ierr=ierr)
   call dev_memcpy_to_device(dst=cache%mat_dev,       src=mat_props, ierr=ierr)
   call dev_memcpy_to_device(dst=cache%mat_col_dev,   src=mat_col,   ierr=ierr)
   call dev_memcpy_to_device(dst=cache%mat_clim_dev,  src=mat_clim,  ierr=ierr)
   call dev_memcpy_to_device(dst=cache%mat_usesc_dev, src=mat_usesc, ierr=ierr)
   call dev_memcpy_to_device(dst=cache%mat_lut_dev,   src=mat_lut,   ierr=ierr)

   if (do_vol) then
      call render_translucent_kbuf_dev(w, h, tile_sz, ntx, cache%cap_tri, cache%cap_tiles, cache%cap_ttris, nmat, &
                                       cache%tri_xy_dev, cache%tri_attr_dev, cache%tri_mid_dev, cache%toff_dev, cache%ttris_dev, &
                                       cache%mat_dev, cache%mat_col_dev, cache%mat_clim_dev, cache%mat_usesc_dev, &
                                       cache%mat_lut_dev, cache%rgb_dev, cache%zbuf_dev, &
                                       merge(1_I4P, 0_I4P, is_ortho), inv_fy, inv_so, hw, hh, zn, &
                                       lkey(1), lkey(2), lkey(3), lfill(1), lfill(2), lfill(3), lrim(1), lrim(2), lrim(3), &
                                       cpos(1), cpos(2), cpos(3), cr(1), cr(2), cr(3), cu(1), cu(2), cu(3), cf(1), cf(2), cf(3), &
                                       lkey_w(1), lkey_w(2), lkey_w(3), 1_I4P, &
                                       nx, ny, nz, nu_x, nu_y, nu_z, nv_x, nv_y, nv_z, &
                                       nbx, nby, nbz, nbow_x, nbow_y, nbow_z, tlx, tly, tlz, &
                                       u8_dev, v32_dev, brick_max_dev, bow_dev, t_light_dev, lut_rgb_dev, lut_sigma_dev, &
                                       merge(1_I4P, 0_I4P, use_fp32), v_min, v_inv_span, &
                                       vlo(1), vlo(2), vlo(3), vhi(1), vhi(2), vhi(3), &
                                       vsp(1), vsp(2), vsp(3), inv_sp(1), inv_sp(2), inv_sp(3), &
                                       bsw(1), bsw(2), bsw(3), min_vis, step_w, &
                                       merge(1_I4P, 0_I4P, do_shade), merge(1_I4P, 0_I4P, do_jit), &
                                       merge(1_I4P, 0_I4P, do_cut), merge(1_I4P, 0_I4P, cut_bow), &
                                       cut_a1, cut_a2, cam_az(1), cam_az(2), cos_cut, &
                                       v_amb, v_dif, v_spc, v_shi, merge(1_I4P, 0_I4P, vol_shad), vol_sh_str, scat_g)
   else
      call render_translucent_kbuf_dev(w, h, tile_sz, ntx, cache%cap_tri, cache%cap_tiles, cache%cap_ttris, nmat, &
                                       cache%tri_xy_dev, cache%tri_attr_dev, cache%tri_mid_dev, cache%toff_dev, cache%ttris_dev, &
                                       cache%mat_dev, cache%mat_col_dev, cache%mat_clim_dev, cache%mat_usesc_dev, &
                                       cache%mat_lut_dev, cache%rgb_dev, cache%zbuf_dev, &
                                       merge(1_I4P, 0_I4P, is_ortho), inv_fy, inv_so, hw, hh, zn, &
                                       lkey(1), lkey(2), lkey(3), lfill(1), lfill(2), lfill(3), lrim(1), lrim(2), lrim(3), &
                                       cpos(1), cpos(2), cpos(3), cr(1), cr(2), cr(3), cu(1), cu(2), cu(3), cf(1), cf(2), cf(3), &
                                       lkey_w(1), lkey_w(2), lkey_w(3), 0_I4P, &
                                       1_I4P, 1_I4P, 1_I4P, 1_I4P, 1_I4P, 1_I4P, 1_I4P, 1_I4P, 1_I4P, &
                                       1_I4P, 1_I4P, 1_I4P, 1_I4P, 1_I4P, 1_I4P, 1_I4P, 1_I4P, 1_I4P, &
                                       cache%dum_i1_dev, cache%dum_r4_dev, cache%dum_i4_dev, cache%dum_i1_dev, &
                                       cache%dum_r4_dev, cache%dum_lrgb_dev, cache%dum_lsig_dev, &
                                       0_I4P, 0.0_R4P, 1.0_R4P, &
                                       0.0_R4P, 0.0_R4P, 0.0_R4P, 1.0_R4P, 1.0_R4P, 1.0_R4P, &
                                       1.0_R4P, 1.0_R4P, 1.0_R4P, 1.0_R4P, 1.0_R4P, 1.0_R4P, &
                                       8.0_R4P, 8.0_R4P, 8.0_R4P, 256_I4P, 0.5_R4P, &
                                       0_I4P, 0_I4P, 0_I4P, 0_I4P, 2_I4P, 3_I4P, 1.0_R4P, 0.0_R4P, 1.0_R4P, &
                                       0.5_R4P, 0.5_R4P, 0.1_R4P, 20.0_R4P, 0_I4P, 0.0_R4P, 0.0_R4P)
   endif
   call gpu_sync()
   call dev_memcpy_from_device(dst=rgb, src=cache%rgb_dev, ierr=ierr)
   cache%has_dev_frame = .true.
   ran_on_gpu = .true.
   endsubroutine render_translucent_gpu

   subroutine render_translucent_kbuf_dev(w, h, tile_sz, ntx, cap_tri, cap_tiles, cap_ttris, nmat, &
                                          tri_xy_dev, tri_attr_dev, tri_mid_dev, toff_dev, ttris_dev, &
                                          mat_dev, mat_col_dev, mat_clim_dev, mat_usesc_dev, mat_lut_dev, &
                                          rgb_dev, zbuf_dev, &
                                          is_ortho_i, inv_fy, inv_so, hw, hh, zn, &
                                          lk1, lk2, lk3, lf1, lf2, lf3, lr1, lr2, lr3, &
                                          cp1, cp2, cp3, cr1, cr2, cr3, cu1, cu2, cu3, cf1, cf2, cf3, &
                                          lkw1, lkw2, lkw3, do_vol_i, &
                                          nx, ny, nz, nu_x, nu_y, nu_z, nv_x, nv_y, nv_z, &
                                          nbx, nby, nbz, nbow_x, nbow_y, nbow_z, tlx, tly, tlz, &
                                          u8_dev, v32_dev, brick_max_dev, bow_dev, t_light_dev, lut_rgb_dev, lut_sigma_dev, &
                                          use_fp32_i, v_min, v_inv_span, &
                                          vlo1, vlo2, vlo3, vhi1, vhi2, vhi3, &
                                          vsp1, vsp2, vsp3, inv_sp1, inv_sp2, inv_sp3, &
                                          bsw1, bsw2, bsw3, min_vis, step_w, &
                                          do_shade_i, do_jit_i, do_cut_i, cut_bow_i, &
                                          cut_a1, cut_a2, cam_az1, cam_az2, cos_cut, &
                                          v_amb, v_dif, v_spc, v_shi, vol_shad_i, vol_sh_str, scat_g)
   !< FUNDAL device kernel: zero-atomic per-pixel K-buffer (`K = 8`) translucent mesh rasterization interleaved with
   !< inline FP32/`u8` volume raycasting over device-resident `(rgb_dev, zbuf_dev)`.
   integer(I4P), intent(in)    :: w, h, tile_sz, ntx, cap_tri, cap_tiles, cap_ttris, nmat
   real(R4P),    intent(in)    :: tri_xy_dev(7, cap_tri), tri_attr_dev(15, cap_tri)
   integer(I4P), intent(in)    :: tri_mid_dev(cap_tri), toff_dev(cap_tiles + 1_I4P), ttris_dev(cap_ttris)
   real(R4P),    intent(in)    :: mat_dev(6, nmat), mat_col_dev(3, nmat), mat_clim_dev(2, nmat), mat_lut_dev(3, 256_I4P, nmat)
   integer(I4P), intent(in)    :: mat_usesc_dev(nmat)
   real(R4P),    intent(inout) :: rgb_dev(3, w, h)
   real(R4P),    intent(in)    :: zbuf_dev(w, h)
   integer(I4P), intent(in)    :: is_ortho_i, do_vol_i
   real(R4P),    intent(in)    :: inv_fy, inv_so, hw, hh, zn
   real(R4P),    intent(in)    :: lk1, lk2, lk3, lf1, lf2, lf3, lr1, lr2, lr3
   real(R4P),    intent(in)    :: cp1, cp2, cp3, cr1, cr2, cr3, cu1, cu2, cu3, cf1, cf2, cf3, lkw1, lkw2, lkw3
   integer(I4P), intent(in)    :: nx, ny, nz, nu_x, nu_y, nu_z, nv_x, nv_y, nv_z
   integer(I4P), intent(in)    :: nbx, nby, nbz, nbow_x, nbow_y, nbow_z, tlx, tly, tlz
   integer(I1P), intent(in)    :: u8_dev(nu_x, nu_y, nu_z), bow_dev(nbow_x, nbow_y, nbow_z)
   real(R4P),    intent(in)    :: v32_dev(nv_x, nv_y, nv_z), t_light_dev(tlx, tly, tlz)
   integer(I4P), intent(in)    :: brick_max_dev(nbx, nby, nbz)
   real(R4P),    intent(in)    :: lut_rgb_dev(3, 256), lut_sigma_dev(256)
   integer(I4P), intent(in)    :: use_fp32_i, min_vis, do_shade_i, do_jit_i, do_cut_i, cut_bow_i, cut_a1, cut_a2, vol_shad_i
   real(R4P),    intent(in)    :: v_min, v_inv_span, vlo1, vlo2, vlo3, vhi1, vhi2, vhi3
   real(R4P),    intent(in)    :: vsp1, vsp2, vsp3, inv_sp1, inv_sp2, inv_sp3, bsw1, bsw2, bsw3, step_w
   real(R4P),    intent(in)    :: cam_az1, cam_az2, cos_cut, v_amb, v_dif, v_spc, v_shi, vol_sh_str, scat_g

   integer(I4P) :: px, py, tx, ty, tid, t0, t1, k, t_idx, mid, lut_i, lut_i1, cnt, fk, ins, sh, seg
   integer(I4P) :: i0, j0, k0, i1, j1, k1, bx, by, bz, nsteps, st, ic, jc, kc, im, ip, jm, jp, km, kp
   integer(I4P) :: hval, ti0, tj0, tk0, ti1, tj1, tk1, use_hg_i, did_sh, hit_vol
   integer(I8P) :: h64
   real(R4P)    :: kz(K_TRANS), kr(K_TRANS), kg(K_TRANS), kb(K_TRANS), ka(K_TRANS)
   real(R4P)    :: px_c, py_c, sx0, sy0, sx1, sy1, sx2, sy2, inv_a, w0, w1, w2, iz, zv, z_op
   real(R4P)    :: nxv, nyv, nzv, nrm, vx, vy, vz, inv_v, hx, hy, hz, inv_h, sc, fidx
   real(R4P)    :: alb1, alb2, alb3, amb, dif, spc, shi, a_f, ndl1, ndl2, ndh, rim, spec_v, r_c, g_c, b_c
   real(R4P)    :: acc_r, acc_g, acc_b, acc_a, one_ma
   real(R4P)    :: sx_r, sy_r, ro1, ro2, ro3, rd1, rd2, rd3, ird1, ird2, ird3, cos_th, inv_cos
   real(R4P)    :: t0x, t1x, t0y, t1y, t0z, t1z, tmin_v, tmax_v, t_op, t_prev, t_cur, t_st, t_ed, t, t_next, dt, t_skip
   real(R4P)    :: p1, p2, p3, fx, fy, fz, txf, tyf, tzf, blo1, blo2, blo3, bhi1, bhi2, bhi3, b_ex_x, b_ex_y, b_ex_z
   real(R4P)    :: s000, s100, s010, s110, s001, s101, s011, s111, sval, u_lut, tf_w, sig, alpha_s
   real(R4P)    :: cr_s, cg_s, cb_s, gx, gy, gz, g2, inv_g, ndl, hv1, hv2, hv3, shade_f, spec_f, jit_f
   real(R4P)    :: u_c, v_c, r_uv, inv_len1, inv_len2, inv_len3, ftx, fty, ftz, ttx, tty, ttz, t_l
   real(R4P)    :: hg_w, cos_sc, denom_hg, lit_vis, lit_dir

   inv_len1 = 1.0_R4P / max(vhi1 - vlo1, 1.0e-20_R4P)
   inv_len2 = 1.0_R4P / max(vhi2 - vlo2, 1.0e-20_R4P)
   inv_len3 = 1.0_R4P / max(vhi3 - vlo3, 1.0e-20_R4P)
   use_hg_i = merge(1_I4P, 0_I4P, abs(scat_g) > 1.0e-4_R4P)

   !$acc parallel loop independent gang vector collapse(2) &
   !$acc private(kz, kr, kg, kb, ka) &
   !$acc DEVICEVAR(tri_xy_dev, tri_attr_dev, tri_mid_dev, toff_dev, ttris_dev, &
   !$acc           mat_dev, mat_col_dev, mat_clim_dev, mat_usesc_dev, mat_lut_dev, &
   !$acc           rgb_dev, zbuf_dev, u8_dev, v32_dev, brick_max_dev, bow_dev, t_light_dev, lut_rgb_dev, lut_sigma_dev)
   !$omp OMPLOOP collapse(2) &
   !$omp private(kz, kr, kg, kb, ka, tx, ty, tid, t0, t1, k, t_idx, mid, lut_i, lut_i1, cnt, fk, ins, sh, seg, &
   !$omp         i0, j0, k0, i1, j1, k1, bx, by, bz, nsteps, st, ic, jc, kc, im, ip, jm, jp, km, kp, &
   !$omp         hval, ti0, tj0, tk0, ti1, tj1, tk1, did_sh, hit_vol, h64, &
   !$omp         px_c, py_c, sx0, sy0, sx1, sy1, sx2, sy2, inv_a, w0, w1, w2, iz, zv, z_op, &
   !$omp         nxv, nyv, nzv, nrm, vx, vy, vz, inv_v, hx, hy, hz, inv_h, sc, fidx, &
   !$omp         alb1, alb2, alb3, amb, dif, spc, shi, a_f, ndl1, ndl2, ndh, rim, spec_v, r_c, g_c, b_c, &
   !$omp         acc_r, acc_g, acc_b, acc_a, one_ma, &
   !$omp         sx_r, sy_r, ro1, ro2, ro3, rd1, rd2, rd3, ird1, ird2, ird3, cos_th, inv_cos, &
   !$omp         t0x, t1x, t0y, t1y, t0z, t1z, tmin_v, tmax_v, t_op, t_prev, t_cur, t_st, t_ed, t, t_next, dt, t_skip, &
   !$omp         p1, p2, p3, fx, fy, fz, txf, tyf, tzf, blo1, blo2, blo3, bhi1, bhi2, bhi3, b_ex_x, b_ex_y, b_ex_z, &
   !$omp         s000, s100, s010, s110, s001, s101, s011, s111, sval, u_lut, tf_w, sig, alpha_s, &
   !$omp         cr_s, cg_s, cb_s, gx, gy, gz, g2, inv_g, ndl, hv1, hv2, hv3, shade_f, spec_f, jit_f, &
   !$omp         u_c, v_c, r_uv, ftx, fty, ftz, ttx, tty, ttz, t_l, hg_w, cos_sc, denom_hg, lit_vis, lit_dir) &
   !$omp DEVICEPTR(tri_xy_dev, tri_attr_dev, tri_mid_dev, toff_dev, ttris_dev, &
   !$omp           mat_dev, mat_col_dev, mat_clim_dev, mat_usesc_dev, mat_lut_dev, &
   !$omp           rgb_dev, zbuf_dev, u8_dev, v32_dev, brick_max_dev, bow_dev, t_light_dev, lut_rgb_dev, lut_sigma_dev)
   do py = 1_I4P, h
      do px = 1_I4P, w
         tx = (px - 1_I4P) / tile_sz + 1_I4P
         ty = (py - 1_I4P) / tile_sz + 1_I4P
         tid = (ty - 1_I4P) * ntx + tx
         t0 = toff_dev(tid)
         t1 = toff_dev(tid + 1_I4P) - 1_I4P
         if (t1 < t0 .and. do_vol_i == 0_I4P) cycle

         z_op = zbuf_dev(px, py)
         px_c = real(px, R4P) - 0.5_R4P
         py_c = real(py, R4P) - 0.5_R4P
         cnt = 0_I4P

         do k = t0, t1
            t_idx = ttris_dev(k)
            sx0 = tri_xy_dev(1, t_idx) ; sy0 = tri_xy_dev(2, t_idx)
            sx1 = tri_xy_dev(3, t_idx) ; sy1 = tri_xy_dev(4, t_idx)
            sx2 = tri_xy_dev(5, t_idx) ; sy2 = tri_xy_dev(6, t_idx)

            w0 = (sx2 - sx1) * (py_c - sy1) - (sy2 - sy1) * (px_c - sx1)
            if (w0 < 0.0_R4P) cycle
            w1 = (sx0 - sx2) * (py_c - sy2) - (sy0 - sy2) * (px_c - sx2)
            if (w1 < 0.0_R4P) cycle
            w2 = (sx1 - sx0) * (py_c - sy0) - (sy1 - sy0) * (px_c - sx0)
            if (w2 < 0.0_R4P) cycle

            inv_a = tri_xy_dev(7, t_idx)
            w0 = w0 * inv_a ; w1 = w1 * inv_a ; w2 = w2 * inv_a
            if (is_ortho_i /= 0_I4P) then
               zv = w0 * tri_attr_dev(1, t_idx) + w1 * tri_attr_dev(2, t_idx) + w2 * tri_attr_dev(3, t_idx)
            else
               iz = w0 * tri_attr_dev(1, t_idx) + w1 * tri_attr_dev(2, t_idx) + w2 * tri_attr_dev(3, t_idx)
               if (iz <= 1.0e-20_R4P) cycle
               zv = 1.0_R4P / iz
            endif
            if (zv >= z_op) cycle
            if (cnt == K_TRANS) then
               if (zv >= kz(K_TRANS)) cycle
            endif

            mid = tri_mid_dev(t_idx)
            if (is_ortho_i /= 0_I4P) then
               nxv = w0 * tri_attr_dev(4, t_idx) + w1 * tri_attr_dev(7, t_idx) + w2 * tri_attr_dev(10, t_idx)
               nyv = w0 * tri_attr_dev(5, t_idx) + w1 * tri_attr_dev(8, t_idx) + w2 * tri_attr_dev(11, t_idx)
               nzv = w0 * tri_attr_dev(6, t_idx) + w1 * tri_attr_dev(9, t_idx) + w2 * tri_attr_dev(12, t_idx)
               vx = 0.0_R4P ; vy = 0.0_R4P ; vz = -1.0_R4P
            else
               nxv = (w0 * tri_attr_dev(4, t_idx) + w1 * tri_attr_dev(7, t_idx) + w2 * tri_attr_dev(10, t_idx)) * zv
               nyv = (w0 * tri_attr_dev(5, t_idx) + w1 * tri_attr_dev(8, t_idx) + w2 * tri_attr_dev(11, t_idx)) * zv
               nzv = (w0 * tri_attr_dev(6, t_idx) + w1 * tri_attr_dev(9, t_idx) + w2 * tri_attr_dev(12, t_idx)) * zv
               vx = -(px_c - hw) * inv_fy ; vy = (py_c - hh) * inv_fy ; vz = -1.0_R4P
               inv_v = 1.0_R4P / sqrt(vx * vx + vy * vy + vz * vz)
               vx = vx * inv_v ; vy = vy * inv_v ; vz = vz * inv_v
            endif
            nrm = sqrt(nxv * nxv + nyv * nyv + nzv * nzv)
            if (nrm > 1.0e-20_R4P) then
               nxv = nxv / nrm ; nyv = nyv / nrm ; nzv = nzv / nrm
            else
               nxv = 0.0_R4P ; nyv = 0.0_R4P ; nzv = -1.0_R4P
            endif
            if (mat_dev(5, mid) > 0.5_R4P) then
               if (nxv * vx + nyv * vy + nzv * vz < 0.0_R4P) then
                  nxv = -nxv ; nyv = -nyv ; nzv = -nzv
               endif
            endif

            if (mat_usesc_dev(mid) /= 0_I4P) then
               if (is_ortho_i /= 0_I4P) then
                  sc = w0 * tri_attr_dev(13, t_idx) + w1 * tri_attr_dev(14, t_idx) + w2 * tri_attr_dev(15, t_idx)
               else
                  sc = (w0 * tri_attr_dev(13, t_idx) + w1 * tri_attr_dev(14, t_idx) + w2 * tri_attr_dev(15, t_idx)) * zv
               endif
               fidx = (sc - mat_clim_dev(1, mid)) / max(mat_clim_dev(2, mid) - mat_clim_dev(1, mid), 1.0e-20_R4P)
               lut_i = min(255_I4P, max(0_I4P, nint(255.0_R4P * min(1.0_R4P, max(0.0_R4P, fidx)), I4P))) + 1_I4P
               alb1 = mat_lut_dev(1, lut_i, mid) ; alb2 = mat_lut_dev(2, lut_i, mid) ; alb3 = mat_lut_dev(3, lut_i, mid)
            else
               alb1 = mat_col_dev(1, mid) ; alb2 = mat_col_dev(2, mid) ; alb3 = mat_col_dev(3, mid)
            endif

            amb = mat_dev(1, mid) ; dif = mat_dev(2, mid) ; spc = mat_dev(3, mid)
            shi = mat_dev(4, mid) ; a_f = mat_dev(6, mid)
            ndl1 = max(0.0_R4P, nxv * lk1 + nyv * lk2 + nzv * lk3)
            ndl2 = max(0.0_R4P, nxv * lf1 + nyv * lf2 + nzv * lf3)
            rim  = max(0.0_R4P, nxv * lr1 + nyv * lr2 + nzv * lr3)
            hx = lk1 + vx ; hy = lk2 + vy ; hz = lk3 + vz
            inv_h = 1.0_R4P / max(sqrt(hx * hx + hy * hy + hz * hz), 1.0e-20_R4P)
            hx = hx * inv_h ; hy = hy * inv_h ; hz = hz * inv_h
            ndh = max(0.0_R4P, nxv * hx + nyv * hy + nzv * hz)
            if (ndl1 > 0.0_R4P .and. ndh > 1.0e-3_R4P) then
               spec_v = spc * (ndh**shi)
            else
               spec_v = 0.0_R4P
            endif
            r_c = amb + dif * (0.78_R4P * ndl1 + 0.22_R4P * ndl2) + 0.08_R4P * rim
            g_c = min(1.0_R4P, max(0.0_R4P, alb2 * r_c + spec_v))
            b_c = min(1.0_R4P, max(0.0_R4P, alb3 * r_c + spec_v))
            r_c = min(1.0_R4P, max(0.0_R4P, alb1 * r_c + spec_v))

            ins = cnt + 1_I4P
            do fk = 1_I4P, cnt
               if (zv < kz(fk)) then
                  ins = fk
                  exit
               endif
            enddo
            if (ins <= K_TRANS) then
               cnt = min(cnt + 1_I4P, K_TRANS)
               do sh = cnt, ins + 1_I4P, -1_I4P
                  kz(sh) = kz(sh - 1_I4P)
                  kr(sh) = kr(sh - 1_I4P)
                  kg(sh) = kg(sh - 1_I4P)
                  kb(sh) = kb(sh - 1_I4P)
                  ka(sh) = ka(sh - 1_I4P)
               enddo
               kz(ins) = zv ; kr(ins) = r_c ; kg(ins) = g_c ; kb(ins) = b_c ; ka(ins) = a_f
            endif
         enddo

         if (cnt == 0_I4P .and. do_vol_i == 0_I4P) cycle

         acc_r = 0.0_R4P ; acc_g = 0.0_R4P ; acc_b = 0.0_R4P ; acc_a = 0.0_R4P
         if (do_vol_i /= 0_I4P) then
            sx_r = px_c - hw
            sy_r = hh - py_c
            if (is_ortho_i /= 0_I4P) then
               ro1 = cp1 + (sx_r * inv_so) * cr1 + (sy_r * inv_so) * cu1
               ro2 = cp2 + (sx_r * inv_so) * cr2 + (sy_r * inv_so) * cu2
               ro3 = cp3 + (sx_r * inv_so) * cr3 + (sy_r * inv_so) * cu3
               rd1 = cf1 ; rd2 = cf2 ; rd3 = cf3
               inv_cos = 1.0_R4P
            else
               ro1 = cp1 ; ro2 = cp2 ; ro3 = cp3
               rd1 = (sx_r * inv_fy) * cr1 + (sy_r * inv_fy) * cu1 + cf1
               rd2 = (sx_r * inv_fy) * cr2 + (sy_r * inv_fy) * cu2 + cf2
               rd3 = (sx_r * inv_fy) * cr3 + (sy_r * inv_fy) * cu3 + cf3
               cos_th = 1.0_R4P / sqrt(rd1 * rd1 + rd2 * rd2 + rd3 * rd3)
               rd1 = rd1 * cos_th ; rd2 = rd2 * cos_th ; rd3 = rd3 * cos_th
               inv_cos = 1.0_R4P / cos_th
            endif
            if (z_op < Z_INF * 0.5_R4P) then
               t_op = z_op * inv_cos
            else
               t_op = Z_INF
            endif

            hit_vol = 1_I4P
            if (abs(rd1) > 1.0e-12_R4P) then
               ird1 = 1.0_R4P / rd1
               t0x = (vlo1 - ro1) * ird1 ; t1x = (vhi1 - ro1) * ird1
            else
               ird1 = 0.0_R4P
               if (ro1 < vlo1 .or. ro1 > vhi1) hit_vol = 0_I4P
               t0x = -Z_INF ; t1x = Z_INF
            endif
            if (abs(rd2) > 1.0e-12_R4P) then
               ird2 = 1.0_R4P / rd2
               t0y = (vlo2 - ro2) * ird2 ; t1y = (vhi2 - ro2) * ird2
            else
               ird2 = 0.0_R4P
               if (ro2 < vlo2 .or. ro2 > vhi2) hit_vol = 0_I4P
               t0y = -Z_INF ; t1y = Z_INF
            endif
            if (abs(rd3) > 1.0e-12_R4P) then
               ird3 = 1.0_R4P / rd3
               t0z = (vlo3 - ro3) * ird3 ; t1z = (vhi3 - ro3) * ird3
            else
               ird3 = 0.0_R4P
               if (ro3 < vlo3 .or. ro3 > vhi3) hit_vol = 0_I4P
               t0z = -Z_INF ; t1z = Z_INF
            endif
            tmin_v = max(min(t0x, t1x), max(min(t0y, t1y), min(t0z, t1z)))
            tmax_v = min(max(t0x, t1x), min(max(t0y, t1y), max(t0z, t1z)))
            if (tmax_v <= tmin_v .or. tmax_v <= zn * inv_cos) hit_vol = 0_I4P

            if (use_hg_i /= 0_I4P) then
               cos_sc = min(1.0_R4P, max(-1.0_R4P, rd1 * lkw1 + rd2 * lkw2 + rd3 * lkw3))
               denom_hg = max(1.0_R4P + scat_g * scat_g - 2.0_R4P * scat_g * cos_sc, 1.0e-5_R4P)
               hg_w = (1.0_R4P - scat_g * scat_g) / (denom_hg * sqrt(denom_hg))
            else
               hg_w = 1.0_R4P
            endif
            if (do_jit_i /= 0_I4P) then
               h64 = ieor(int(px, I8P) * 73856093_I8P, int(py, I8P) * 19349663_I8P)
               h64 = ieor(h64, ishft(h64, -13_I4P))
               h64 = mod(abs(h64) * 2654435761_I8P, 2147483647_I8P)
               hval = int(iand(ieor(h64, ishft(h64, -11_I4P)), 65535_I8P), I4P)
               jit_f = (real(hval, R4P) + 0.5_R4P) / 65536.0_R4P
            else
               jit_f = 0.5_R4P
            endif

            t_prev = zn * inv_cos
            do seg = 1_I4P, cnt + 1_I4P
               if (seg <= cnt) then
                  t_cur = min(kz(seg) * inv_cos, t_op)
               else
                  t_cur = t_op
               endif
               if (hit_vol /= 0_I4P .and. acc_a < 0.995_R4P .and. t_cur > t_prev + 1.0e-6_R4P) then
                  t_st = max(tmin_v, t_prev)
                  t_ed = min(tmax_v, t_cur)
                  if (t_ed > t_st + 1.0e-6_R4P) then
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
                           if (abs(rd1) > 1.0e-12_R4P) then
                              b_ex_x = merge((bhi1 - ro1) * ird1, (blo1 - ro1) * ird1, rd1 >= 0.0_R4P)
                           else
                              b_ex_x = Z_INF
                           endif
                           if (abs(rd2) > 1.0e-12_R4P) then
                              b_ex_y = merge((bhi2 - ro2) * ird2, (blo2 - ro2) * ird2, rd2 >= 0.0_R4P)
                           else
                              b_ex_y = Z_INF
                           endif
                           if (abs(rd3) > 1.0e-12_R4P) then
                              b_ex_z = merge((bhi3 - ro3) * ird3, (blo3 - ro3) * ird3, rd3 >= 0.0_R4P)
                           else
                              b_ex_z = Z_INF
                           endif
                           t_skip = min(b_ex_x, min(b_ex_y, b_ex_z))
                           t = max(t_next, min(t_skip + 1.0e-4_R4P * step_w, t_ed))
                           cycle
                        endif

                        if (do_cut_i /= 0_I4P) then
                           if (cut_a1 == 1_I4P) then ; u_c = p1 ; elseif (cut_a1 == 2_I4P) then ; u_c = p2 ; else ; u_c = p3 ; endif
                           if (cut_a2 == 1_I4P) then ; v_c = p1 ; elseif (cut_a2 == 2_I4P) then ; v_c = p2 ; else ; v_c = p3 ; endif
                           r_uv = sqrt(u_c * u_c + v_c * v_c)
                           if (r_uv > 1.0e-6_R4P) then
                              if (u_c * cam_az1 + v_c * cam_az2 > cos_cut * r_uv) then
                                 if (cut_bow_i /= 0_I4P) then
                                    ic = min(max(int(floor(fx), I4P) + 1_I4P, 1_I4P), nx)
                                    jc = min(max(int(floor(fy), I4P) + 1_I4P, 1_I4P), ny)
                                    kc = min(max(int(floor(fz), I4P) + 1_I4P, 1_I4P), nz)
                                    if (bow_dev(ic, jc, kc) /= 0_I1P) then
                                       t = t_next ; cycle
                                    endif
                                 else
                                    t = t_next ; cycle
                                 endif
                              endif
                           endif
                        endif

                        fx = fx + 0.5_R4P ; fy = fy + 0.5_R4P ; fz = fz + 0.5_R4P
                        i0 = min(max(int(floor(fx), I4P), 1_I4P), nx) ; i1 = min(i0 + 1_I4P, nx)
                        txf = min(max(fx - real(i0, R4P), 0.0_R4P), 1.0_R4P)
                        j0 = min(max(int(floor(fy), I4P), 1_I4P), ny) ; j1 = min(j0 + 1_I4P, ny)
                        tyf = min(max(fy - real(j0, R4P), 0.0_R4P), 1.0_R4P)
                        k0 = min(max(int(floor(fz), I4P), 1_I4P), nz) ; k1 = min(k0 + 1_I4P, nz)
                        tzf = min(max(fz - real(k0, R4P), 0.0_R4P), 1.0_R4P)

                        if (use_fp32_i /= 0_I4P) then
                           s000 = v32_dev(i0, j0, k0) ; s100 = v32_dev(i1, j0, k0)
                           s010 = v32_dev(i0, j1, k0) ; s110 = v32_dev(i1, j1, k0)
                           s001 = v32_dev(i0, j0, k1) ; s101 = v32_dev(i1, j0, k1)
                           s011 = v32_dev(i0, j1, k1) ; s111 = v32_dev(i1, j1, k1)
                           sval = (1.0_R4P - tzf) * ((1.0_R4P - tyf) * ((1.0_R4P - txf) * s000 + txf * s100) + &
                                                     tyf             * ((1.0_R4P - txf) * s010 + txf * s110)) + &
                                  tzf             * ((1.0_R4P - tyf) * ((1.0_R4P - txf) * s001 + txf * s101) + &
                                                     tyf             * ((1.0_R4P - txf) * s011 + txf * s111))
                           u_lut = min(1.0_R4P, max(0.0_R4P, (sval - v_min) * v_inv_span)) * 255.0_R4P
                           lut_i = min(254_I4P, max(0_I4P, int(floor(u_lut), I4P)))
                           lut_i1 = lut_i + 1_I4P
                           tf_w = u_lut - real(lut_i, R4P)
                           sig = (1.0_R4P - tf_w) * lut_sigma_dev(lut_i + 1_I4P) + tf_w * lut_sigma_dev(lut_i1 + 1_I4P)
                        else
                           s000 = real(iand(int(u8_dev(i0, j0, k0), I4P), 255_I4P), R4P)
                           s100 = real(iand(int(u8_dev(i1, j0, k0), I4P), 255_I4P), R4P)
                           s010 = real(iand(int(u8_dev(i0, j1, k0), I4P), 255_I4P), R4P)
                           s110 = real(iand(int(u8_dev(i1, j1, k0), I4P), 255_I4P), R4P)
                           s001 = real(iand(int(u8_dev(i0, j0, k1), I4P), 255_I4P), R4P)
                           s101 = real(iand(int(u8_dev(i1, j0, k1), I4P), 255_I4P), R4P)
                           s011 = real(iand(int(u8_dev(i0, j1, k1), I4P), 255_I4P), R4P)
                           s111 = real(iand(int(u8_dev(i1, j1, k1), I4P), 255_I4P), R4P)
                           sval = (1.0_R4P - tzf) * ((1.0_R4P - tyf) * ((1.0_R4P - txf) * s000 + txf * s100) + &
                                                     tyf             * ((1.0_R4P - txf) * s010 + txf * s110)) + &
                                  tzf             * ((1.0_R4P - tyf) * ((1.0_R4P - txf) * s001 + txf * s101) + &
                                                     tyf             * ((1.0_R4P - txf) * s011 + txf * s111))
                           lut_i = min(255_I4P, max(0_I4P, nint(sval, I4P)))
                           lut_i1 = lut_i ; tf_w = 0.0_R4P
                           sig = lut_sigma_dev(lut_i + 1_I4P)
                        endif

                        if (sig > 1.0e-6_R4P) then
                           alpha_s = 1.0_R4P - exp(-sig * dt)
                           if (use_fp32_i /= 0_I4P) then
                              cr_s = (1.0_R4P - tf_w) * lut_rgb_dev(1, lut_i + 1_I4P) + tf_w * lut_rgb_dev(1, lut_i1 + 1_I4P)
                              cg_s = (1.0_R4P - tf_w) * lut_rgb_dev(2, lut_i + 1_I4P) + tf_w * lut_rgb_dev(2, lut_i1 + 1_I4P)
                              cb_s = (1.0_R4P - tf_w) * lut_rgb_dev(3, lut_i + 1_I4P) + tf_w * lut_rgb_dev(3, lut_i1 + 1_I4P)
                           else
                              cr_s = lut_rgb_dev(1, lut_i + 1_I4P)
                              cg_s = lut_rgb_dev(2, lut_i + 1_I4P)
                              cb_s = lut_rgb_dev(3, lut_i + 1_I4P)
                           endif

                           t_l = 1.0_R4P
                           if (vol_shad_i /= 0_I4P) then
                              ftx = min(max((p1 - vlo1) * inv_len1 * real(tlx - 1_I4P, R4P), 0.0_R4P), real(tlx - 1_I4P, R4P))
                              fty = min(max((p2 - vlo2) * inv_len2 * real(tly - 1_I4P, R4P), 0.0_R4P), real(tly - 1_I4P, R4P))
                              ftz = min(max((p3 - vlo3) * inv_len3 * real(tlz - 1_I4P, R4P), 0.0_R4P), real(tlz - 1_I4P, R4P))
                              ti0 = int(ftx, I4P) + 1_I4P ; tj0 = int(fty, I4P) + 1_I4P ; tk0 = int(ftz, I4P) + 1_I4P
                              ti1 = min(ti0 + 1_I4P, tlx) ; tj1 = min(tj0 + 1_I4P, tly) ; tk1 = min(tk0 + 1_I4P, tlz)
                              ttx = ftx - real(ti0 - 1_I4P, R4P)
                              tty = fty - real(tj0 - 1_I4P, R4P)
                              ttz = ftz - real(tk0 - 1_I4P, R4P)
                              t_l = ((t_light_dev(ti0, tj0, tk0) * (1.0_R4P - ttx) + t_light_dev(ti1, tj0, tk0) * ttx) * &
                                     (1.0_R4P - tty) + &
                                     (t_light_dev(ti0, tj1, tk0) * (1.0_R4P - ttx) + t_light_dev(ti1, tj1, tk0) * ttx) * &
                                     tty) * (1.0_R4P - ttz) + &
                                    ((t_light_dev(ti0, tj0, tk1) * (1.0_R4P - ttx) + t_light_dev(ti1, tj0, tk1) * ttx) * &
                                     (1.0_R4P - tty) + &
                                     (t_light_dev(ti0, tj1, tk1) * (1.0_R4P - ttx) + t_light_dev(ti1, tj1, tk1) * ttx) * &
                                     tty) * ttz
                           endif

                           did_sh = 0_I4P
                           if (do_shade_i /= 0_I4P) then
                              if (use_fp32_i /= 0_I4P) then
                                 gx = ((1.0_R4P - tzf) * ((1.0_R4P - tyf) * (s100 - s000) + tyf * (s110 - s010)) + &
                                       tzf             * ((1.0_R4P - tyf) * (s101 - s001) + tyf * (s111 - s011))) * inv_sp1
                                 gy = ((1.0_R4P - tzf) * ((1.0_R4P - txf) * (s010 - s000) + txf * (s110 - s100)) + &
                                       tzf             * ((1.0_R4P - txf) * (s011 - s001) + txf * (s111 - s101))) * inv_sp2
                                 gz = ((1.0_R4P - tyf) * ((1.0_R4P - txf) * (s001 - s000) + txf * (s101 - s100)) + &
                                       tyf             * ((1.0_R4P - txf) * (s011 - s010) + txf * (s111 - s110))) * inv_sp3
                              else
                                 ic = min(max(nint(fx, I4P), 1_I4P), nx)
                                 jc = min(max(nint(fy, I4P), 1_I4P), ny)
                                 kc = min(max(nint(fz, I4P), 1_I4P), nz)
                                 im = max(ic - 1_I4P, 1_I4P) ; ip = min(ic + 1_I4P, nx)
                                 jm = max(jc - 1_I4P, 1_I4P) ; jp = min(jc + 1_I4P, ny)
                                 km = max(kc - 1_I4P, 1_I4P) ; kp = min(kc + 1_I4P, nz)
                                 gx = real(iand(int(u8_dev(ip, jc, kc), I4P), 255_I4P) - &
                                           iand(int(u8_dev(im, jc, kc), I4P), 255_I4P), R4P)
                                 gy = real(iand(int(u8_dev(ic, jp, kc), I4P), 255_I4P) - &
                                           iand(int(u8_dev(ic, jm, kc), I4P), 255_I4P), R4P)
                                 gz = real(iand(int(u8_dev(ic, jc, kp), I4P), 255_I4P) - &
                                           iand(int(u8_dev(ic, jc, km), I4P), 255_I4P), R4P)
                              endif
                              g2 = gx * gx + gy * gy + gz * gz
                              if ((use_fp32_i /= 0_I4P .and. g2 > 1.0e-12_R4P) .or. &
                                  (use_fp32_i == 0_I4P .and. g2 > 1.0_R4P)) then
                                 did_sh = 1_I4P
                                 inv_g = 1.0_R4P / sqrt(g2)
                                 gx = gx * inv_g ; gy = gy * inv_g ; gz = gz * inv_g
                                 if (-(gx * rd1 + gy * rd2 + gz * rd3) < 0.0_R4P) then
                                    gx = -gx ; gy = -gy ; gz = -gz
                                 endif
                                 ndl = max(0.0_R4P, gx * lkw1 + gy * lkw2 + gz * lkw3)
                                 hv1 = lkw1 - rd1 ; hv2 = lkw2 - rd2 ; hv3 = lkw3 - rd3
                                 inv_h = 1.0_R4P / max(sqrt(hv1 * hv1 + hv2 * hv2 + hv3 * hv3), 1.0e-20_R4P)
                                 ndh = max(0.0_R4P, (gx * hv1 + gy * hv2 + gz * hv3) * inv_h)
                                 if (vol_shad_i /= 0_I4P .or. use_hg_i /= 0_I4P) then
                                    lit_vis = merge((1.0_R4P - vol_sh_str) + vol_sh_str * t_l, 1.0_R4P, vol_shad_i /= 0_I4P)
                                    lit_dir = merge((1.0_R4P - vol_sh_str) + vol_sh_str * t_l * hg_w, hg_w, vol_shad_i /= 0_I4P)
                                    shade_f = v_amb * lit_vis + v_dif * ndl * lit_dir
                                    if (ndl > 0.0_R4P .and. ndh > 1.0e-3_R4P) then
                                       spec_f = v_spc * (ndh**v_shi) * t_l
                                    else
                                       spec_f = 0.0_R4P
                                    endif
                                 else
                                    shade_f = v_amb + v_dif * ndl
                                    if (ndl > 0.0_R4P .and. ndh > 1.0e-3_R4P) then
                                       spec_f = v_spc * (ndh**v_shi)
                                    else
                                       spec_f = 0.0_R4P
                                    endif
                                 endif
                                 cr_s = min(1.0_R4P, cr_s * shade_f + spec_f)
                                 cg_s = min(1.0_R4P, cg_s * shade_f + spec_f)
                                 cb_s = min(1.0_R4P, cb_s * shade_f + spec_f)
                              endif
                           endif
                           if (did_sh == 0_I4P .and. (vol_shad_i /= 0_I4P .or. use_hg_i /= 0_I4P)) then
                              lit_vis = merge((1.0_R4P - vol_sh_str) + vol_sh_str * t_l, 1.0_R4P, vol_shad_i /= 0_I4P)
                              lit_dir = merge((1.0_R4P - vol_sh_str) + vol_sh_str * t_l * hg_w, hg_w, vol_shad_i /= 0_I4P)
                              shade_f = lit_vis * (0.35_R4P + 0.65_R4P * lit_dir)
                              cr_s = min(1.0_R4P, cr_s * shade_f)
                              cg_s = min(1.0_R4P, cg_s * shade_f)
                              cb_s = min(1.0_R4P, cb_s * shade_f)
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
                  endif
               endif

               if (seg <= cnt .and. acc_a < 0.995_R4P) then
                  one_ma = 1.0_R4P - acc_a
                  a_f = ka(seg)
                  acc_r = acc_r + one_ma * a_f * kr(seg)
                  acc_g = acc_g + one_ma * a_f * kg(seg)
                  acc_b = acc_b + one_ma * a_f * kb(seg)
                  acc_a = acc_a + one_ma * a_f
               endif
               t_prev = t_cur
               if (acc_a >= 0.995_R4P) exit
            enddo
         else
            do fk = 1_I4P, cnt
               one_ma = 1.0_R4P - acc_a
               a_f = ka(fk)
               acc_r = acc_r + one_ma * a_f * kr(fk)
               acc_g = acc_g + one_ma * a_f * kg(fk)
               acc_b = acc_b + one_ma * a_f * kb(fk)
               acc_a = acc_a + one_ma * a_f
               if (acc_a >= 0.995_R4P) exit
            enddo
         endif

         if (acc_a > 0.0_R4P) then
            one_ma = 1.0_R4P - acc_a
            rgb_dev(1, px, py) = min(1.0_R4P, max(0.0_R4P, acc_r + one_ma * rgb_dev(1, px, py)))
            rgb_dev(2, px, py) = min(1.0_R4P, max(0.0_R4P, acc_g + one_ma * rgb_dev(2, px, py)))
            rgb_dev(3, px, py) = min(1.0_R4P, max(0.0_R4P, acc_b + one_ma * rgb_dev(3, px, py)))
         endif
      enddo
   enddo
   endsubroutine render_translucent_kbuf_dev
endmodule foresight_render3d_kernels
