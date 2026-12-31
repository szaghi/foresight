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
use penf, only : I4P, R4P

implicit none
private
public :: rasterize_shadow_map_dev
public :: rasterize_tiles_dev
public :: render3d_gpu_cache
public :: render_opaque_gpu
public :: shade_deferred_dev
public :: shade_deferred_gpu

integer(I4P), parameter :: TILE_SIZE     = 32_I4P
integer(I4P), parameter :: GPU_TILE_SIZE = 8_I4P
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
   real(R4P),    pointer :: mat_dev(:,:)      => null() !< `(5, nmat)`: amb, dif, spc, shi, two_sided(0/1).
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
      call dev_alloc(fptr_dev=cache%mat_dev,       ubounds=[5_I4P, nmat],          ierr=ierr, label='r3d_mat')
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
   real(R4P),                intent(in),    target :: mat_props(5, nmat), mat_col(3, nmat), mat_clim(2, nmat)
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
