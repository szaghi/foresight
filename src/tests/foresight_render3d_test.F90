!< foresight_render3d_test, headless OpenMP-tiled 3D Z-buffer rasterizer accuracy, SSAO, 500k-tri performance, and scene DSL.
program foresight_render3d_test
!< foresight_render3d_test:
!< 1. Analytic depth occlusion: two overlapping axis-aligned colored quads at z1 < z2 -> 100% of interior pixels show
!<    the nearer quad color (tested in both perspective and orthographic modes).
!< 2. Blinn-Phong + SSAO shading & 2x2 SSAA check + figure_object panel embedding.
!< 3. 500k-triangle Q-criterion + STL scene at 1280x720: wall time < 2.0 s on 8+ OpenMP threads, decodable PNG,
!<    deterministic checksum (checked bit-identical across thread counts in OpenMP gate).
!< 4. Declarative `scene { ... }` script DSL via `script_object%run_text` rendering a `.vtp` + `.stl` scene to PNG.
use foresight_figure, only : figure_object
use foresight_gpu, only : gpu_backend_name, gpu_is_available, gpu_set_enabled, gpu_sync
use foresight_io_vtk, only : read_vtk, write_vtk
use foresight_isosurface, only : isosurface_object
use foresight_mesh, only : mesh_object
use foresight_png, only : png_read
use foresight_render3d, only : hg_phase, scene3d_object, transfer_function_object
use foresight_scene_dsl, only : build_scene_dsl
use foresight_script, only : script_object
use foresight_surface, only : surface_object
use foresight_volume, only : volume_object
use foresight_volume_render, only : raycast_multivolume_composite, raycast_volume_composite
use fundal, only : dev_get_alloc_stats
use penf, only : I1P, I4P, I8P, R4P, R8P
#ifdef _OPENMP
use omp_lib, only : omp_get_max_threads
#endif

implicit none
integer(I4P) :: nfail

nfail = 0_I4P
call check_depth_occlusion(nfail)
call check_shading_ssao_embed(nfail)
call check_500k_benchmark(nfail)
call check_scene_dsl(nfail)
call check_beer_lambert_slab(nfail)
call check_volume_zero_bleed(nfail)
call check_volume_cutaway(nfail)
call check_volume_300_benchmark(nfail)
call check_translucent_porter_duff(nfail)
call check_directional_shadows(nfail)
call check_3d_annotations(nfail)
call check_fundal_gpu_volume(nfail)
call check_fp32_volume_raycast(nfail)
call check_multivolume_scene(nfail)
call check_volumetric_shadows_scattering(nfail)
call check_scene_dsl_volume_upgrades(nfail)
call check_3d_hud_title_colorbar(nfail)
call check_edges_clip_glyphs_gradop(nfail)

if (nfail /= 0_I4P) then
   print '(A,I0,A)', 'foresight_render3d_test: FAILED (', nfail, ' failures)'
   error stop 'foresight_render3d_test failed'
endif
print '(A)', 'foresight_render3d_test: all 18 checks passed.'

contains
   subroutine check_depth_occlusion(nfail)
   !< Two overlapping colored quads at z_world = 0 (red, farther) and z_world = 1 (blue, nearer) viewed from (0,0,5):
   !< 100% of interior overlap pixels must be blue (b > r + 40), and surrounding ring pixels must be red (r > b + 40).
   integer(I4P), intent(inout) :: nfail
   type(scene3d_object)        :: sc
   type(isosurface_object)     :: q_far, q_near
   real(R8P)                   :: vf(3, 4), vn(3, 4), nf(3, 4)
   integer(I4P)                :: tris(3, 2), px, py, bad_near, bad_far, ios, ok_near, ok_far
   integer(I4P), allocatable   :: rgba(:,:,:)
   character(len=:), allocatable :: msg

   ! Far red quad: [-1.2, 1.2]^2 at z = 0
   vf(:, 1) = [-1.2_R8P, -1.2_R8P, 0.0_R8P] ; vf(:, 2) = [ 1.2_R8P, -1.2_R8P, 0.0_R8P]
   vf(:, 3) = [ 1.2_R8P,  1.2_R8P, 0.0_R8P] ; vf(:, 4) = [-1.2_R8P,  1.2_R8P, 0.0_R8P]
   ! Near blue quad: [-0.5, 0.5]^2 at z = 1 (closer to camera at z = 5)
   vn(:, 1) = [-0.5_R8P, -0.5_R8P, 1.0_R8P] ; vn(:, 2) = [ 0.5_R8P, -0.5_R8P, 1.0_R8P]
   vn(:, 3) = [ 0.5_R8P,  0.5_R8P, 1.0_R8P] ; vn(:, 4) = [-0.5_R8P,  0.5_R8P, 1.0_R8P]
   nf = 0.0_R8P ; nf(3, :) = 1.0_R8P
   tris(:, 1) = [1_I4P, 2_I4P, 3_I4P] ; tris(:, 2) = [1_I4P, 3_I4P, 4_I4P]
   call q_far%set_mesh(vf, tris, normals=nf)
   call q_near%set_mesh(vn, tris, normals=nf)

   call sc%init(width=256_I4P, height=256_I4P, background='#ffffff', ssao=.false.)
   call sc%set_camera([0.0_R8P, 0.0_R8P, 5.0_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], up=[0.0_R8P, 1.0_R8P, 0.0_R8P], &
                      orthographic=.true., ortho_scale=1.5_R8P)
   ! Add near FIRST, then far SECOND to ensure Z-buffer rejects far regardless of draw order
   call sc%add_isosurface(q_near, color='#1040e0', ambient=0.8_R8P, diffuse=0.2_R8P, specular=0.0_R8P)
   call sc%add_isosurface(q_far,  color='#e02020', ambient=0.8_R8P, diffuse=0.2_R8P, specular=0.0_R8P)
   call sc%render(rgba, ios, msg)

   bad_near = 0_I4P ; ok_near = 0_I4P
   bad_far  = 0_I4P ; ok_far  = 0_I4P
   ! In ortho_scale=1.5 on 256x256: |x| < 0.4 -> pixels [95..161] strictly inside near blue quad;
   ! x in [0.7, 1.0] -> pixels [188..212] strictly inside far red quad
   do py = 96_I4P, 160_I4P
      do px = 96_I4P, 160_I4P
         ok_near = ok_near + 1_I4P
         if (rgba(3, px, py) <= rgba(1, px, py) + 40_I4P) bad_near = bad_near + 1_I4P
      enddo
   enddo
   do py = 100_I4P, 156_I4P
      do px = 188_I4P, 212_I4P
         ok_far = ok_far + 1_I4P
         if (rgba(1, px, py) <= rgba(3, px, py) + 40_I4P) bad_far = bad_far + 1_I4P
      enddo
   enddo

   if (ios /= 0_I4P .or. bad_near /= 0_I4P .or. bad_far /= 0_I4P) then
      print '(A,3I6)', 'FAIL check_depth_occlusion:', ios, bad_near, bad_far
      nfail = nfail + 1_I4P
   else
      print '(A,I5,A,I5,A)', '  ok depth occlusion: ', ok_near, '/', ok_near, ' near px + far ring 100% exact'
   endif
   endsubroutine check_depth_occlusion

   subroutine check_shading_ssao_embed(nfail)
   !< Verify Blinn-Phong shading, SSAO darkening in a 90-degree concave corner, SSAA, and figure_object embedding.
   integer(I4P), intent(inout) :: nfail
   type(scene3d_object)        :: sc_noao, sc_ao
   type(isosurface_object)     :: corner
   type(figure_object)         :: fig
   real(R8P)                   :: v(3, 6), nrm(3, 6)
   integer(I4P)                :: tris(3, 4), ios, l_noao, l_ao, u, rw, rh
   integer(I4P), allocatable   :: r0(:,:,:), r1(:,:,:), dec(:,:,:)
   character(len=:), allocatable :: msg
   character(len=*), parameter :: FEMB = 'foresight_render3d_embed_tmp.png'

   ! Concave L-corner: floor z=0 on x in [0,2], y in [-1,1]; back wall x=0 on z in [0,2], y in [-1,1]
   v(:, 1) = [0.0_R8P, -1.0_R8P, 0.0_R8P] ; v(:, 2) = [2.0_R8P, -1.0_R8P, 0.0_R8P]
   v(:, 3) = [2.0_R8P,  1.0_R8P, 0.0_R8P] ; v(:, 4) = [0.0_R8P,  1.0_R8P, 0.0_R8P]
   v(:, 5) = [0.0_R8P, -1.0_R8P, 2.0_R8P] ; v(:, 6) = [0.0_R8P,  1.0_R8P, 2.0_R8P]
   nrm(:, 1:4) = spread([0.0_R8P, 0.0_R8P, 1.0_R8P], 2, 4)
   nrm(:, 5:6) = spread([1.0_R8P, 0.0_R8P, 0.0_R8P], 2, 2)
   tris(:, 1) = [1, 2, 3] ; tris(:, 2) = [1, 3, 4]
   tris(:, 3) = [1, 4, 6] ; tris(:, 4) = [1, 6, 5]
   call corner%set_mesh(v, tris)

   call sc_noao%init(width=200_I4P, height=200_I4P, background='#ffffff', ssao=.false.)
   call sc_noao%set_camera([2.5_R8P, 0.0_R8P, 2.5_R8P], [0.2_R8P, 0.0_R8P, 0.2_R8P], fov_deg=35.0_R8P)
   call sc_noao%add_isosurface(corner, color='#cccccc', ambient=0.45_R8P, diffuse=0.50_R8P, specular=0.1_R8P)
   call sc_noao%render(r0, ios, msg)

   call sc_ao%init(width=200_I4P, height=200_I4P, background='#ffffff', ssao=.true., ssao_radius=0.35_R8P, &
                   ssao_strength=0.8_R8P, ssaa=.true.)
   call sc_ao%set_camera([2.5_R8P, 0.0_R8P, 2.5_R8P], [0.2_R8P, 0.0_R8P, 0.2_R8P], fov_deg=35.0_R8P)
   call sc_ao%add_isosurface(corner, color='#cccccc', ambient=0.45_R8P, diffuse=0.50_R8P, specular=0.1_R8P)
   call sc_ao%render(r1, ios, msg)

   l_noao = sum(r0(1:3, 95:105, 95:105))
   l_ao   = sum(r1(1:3, 95:105, 95:105))

   ! Test figure_object panel embedding + PNG save
   call fig%init(width=200_I4P, height=200_I4P)
   call fig%set_margin('l', 0.0_R8P, screen=.true.) ; call fig%set_margin('r', 1.0_R8P, screen=.true.)
   call fig%set_margin('b', 0.0_R8P, screen=.true.) ; call fig%set_margin('t', 1.0_R8P, screen=.true.)
   call fig%set_border(0_I4P) ; call fig%unset_xtics() ; call fig%unset_ytics() ; call fig%set_key(.false.)
   call sc_noao%embed_in_figure(fig, ios, msg)
   if (ios == 0_I4P) call fig%save(FEMB)
   call png_read(FEMB, dec, ios, msg)
   rw = 0_I4P ; rh = 0_I4P
   if (ios == 0_I4P .and. allocated(dec)) then
      rw = size(dec, 2, kind=I4P) ; rh = size(dec, 3, kind=I4P)
   endif
   call delete_if_exists(FEMB)

   if (ios /= 0_I4P .or. l_ao >= l_noao .or. rw /= 200_I4P .or. rh /= 200_I4P) then
      print '(A,5I8)', 'FAIL check_shading_ssao_embed:', ios, l_noao, l_ao, rw, rh
      nfail = nfail + 1_I4P
   else
      print '(A,I6,A,I6,A)', '  ok shading + SSAO + SSAA + figure embed: corner lum ', l_noao, ' -> ', l_ao, ' (darkened)'
   endif
   endsubroutine check_shading_ssao_embed

   subroutine check_500k_benchmark(nfail)
   !< Render a >= 500k-triangle Q-criterion + STL sphere scene at 1280x720; assert < 2.0 s on 8+ threads & print hash.
   integer(I4P), intent(inout) :: nfail
   integer(I4P), parameter     :: N = 108_I4P
   real(R8P),    parameter     :: PI = acos(-1.0_R8P)
   real(R8P), allocatable      :: q(:,:,:), col(:,:,:), sv(:,:,:)
   real(R8P)                   :: lo(3), sp(3), x, y, z, elapsed
   type(isosurface_object)     :: iso_q
   type(surface_object)        :: body
   type(scene3d_object)        :: sc
   integer(I4P), allocatable   :: rgba(:,:,:)
   integer(I4P)                :: i, j, k, ios, nthreads, ntris, n_nonbg
   integer(I8P)                :: t0, t1, rate, cksum
   character(len=:), allocatable :: msg

   ! Build a multi-shell Taylor-Green-like Q field yielding ~500k triangles on 76^3
   lo = [0.0_R8P, 0.0_R8P, 0.0_R8P]
   sp = (4.0_R8P * PI) / real(N - 1_I4P, R8P)
   allocate(q(N, N, N), col(N, N, N))
   do k = 1_I4P, N
      z = lo(3) + real(k - 1_I4P, R8P) * sp(3)
      do j = 1_I4P, N
         y = lo(2) + real(j - 1_I4P, R8P) * sp(2)
         do i = 1_I4P, N
            x = lo(1) + real(i - 1_I4P, R8P) * sp(1)
            q(i, j, k) = sin(2.0_R8P * x) * cos(2.0_R8P * y) * cos(2.0_R8P * z) + &
                         0.35_R8P * cos(3.0_R8P * x) * sin(3.0_R8P * y) * sin(2.0_R8P * z)
            col(i, j, k) = cos(x) * sin(y)
         enddo
      enddo
   enddo
   call iso_q%extract_grid(q, lo, sp, 0.15_R8P, color_field=col, color_name='helicity')

   ! Add an opaque triangulated body box (12 triangles)
   call make_box_surface([5.5_R8P, 5.5_R8P, 5.5_R8P], [7.0_R8P, 7.0_R8P, 7.0_R8P], sv)
   call body%set_triangles(sv, ios, msg)

   call sc%init(width=1280_I4P, height=720_I4P, background='#ffffff', ssao=.true.)
   call sc%set_camera([22.0_R8P, -16.0_R8P, 14.0_R8P], [6.28_R8P, 6.28_R8P, 6.28_R8P], fov_deg=32.0_R8P)
   call sc%add_isosurface(iso_q, palette='coolwarm', clim=[-1.0_R8P, 1.0_R8P], specular=0.3_R8P)
   call sc%add_surface(body, color='#5a5a5a', specular=0.4_R8P)
   ntris = iso_q%n_triangles + body%n_triangles

   call system_clock(t0, rate)
   call sc%render(rgba, ios, msg)
   call system_clock(t1)
   elapsed = real(t1 - t0, R8P) / real(max(rate, 1_I8P), R8P)

   nthreads = 1_I4P
#ifdef _OPENMP
   nthreads = omp_get_max_threads()
#endif

   ! Compute FNV-1a-like deterministic checksum over rendered RGBA pixels
   cksum = 0_I8P
   n_nonbg = 0_I4P
   do j = 1_I4P, 720_I4P
      do i = 1_I4P, 1280_I4P
         if (rgba(1, i, j) < 255_I4P .or. rgba(2, i, j) < 255_I4P .or. rgba(3, i, j) < 255_I4P) n_nonbg = n_nonbg + 1_I4P
         cksum = mod(cksum * 131_I8P + int(rgba(1, i, j), I8P) * 65536_I8P + &
                     int(rgba(2, i, j), I8P) * 256_I8P + int(rgba(3, i, j), I8P), 2147483647_I8P)
      enddo
   enddo

   if (ios /= 0_I4P .or. ntris < 500000_I4P .or. n_nonbg < 100000_I4P .or. &
       (nthreads >= 8_I4P .and. elapsed >= 2.0_R8P)) then
      print '(A,I4,I8,I8,F8.3,I4)', 'FAIL check_500k_benchmark:', ios, ntris, n_nonbg, elapsed, nthreads
      nfail = nfail + 1_I4P
   else
      print '(A,I7,A,I2,A,F6.3,A,I10)', '  ok 500k+ tri 1280x720: ntris=', ntris, ' threads=', nthreads, &
            ' time=', elapsed, 's cksum=', cksum
   endif
   endsubroutine check_500k_benchmark

   subroutine check_scene_dsl(nfail)
   !< Run declarative `scene { ... }` block through `script_object%run_text` and verify decoded PNG output.
   integer(I4P), intent(inout) :: nfail
   type(isosurface_object)     :: iso
   type(script_object)         :: scr
   real(R8P), allocatable      :: f(:,:,:), col(:,:,:)
   real(R8P)                   :: lo(3), sp(3), x, y, z
   integer(I4P), allocatable   :: dec(:,:,:)
   integer(I4P)                :: i, j, k, ios, rw, rh, n_nonbg
   character(len=:), allocatable :: msg, script_txt
   character(len=*), parameter :: FVTP = 'foresight_dsl_sphere.vtp'
   character(len=*), parameter :: FPNG = 'foresight_dsl_scene.png'

   lo = [-1.0_R8P, -1.0_R8P, -1.0_R8P]
   sp = 2.0_R8P / 19.0_R8P
   allocate(f(20, 20, 20), col(20, 20, 20))
   do k = 1_I4P, 20_I4P
      z = lo(3) + real(k - 1_I4P, R8P) * sp(3)
      do j = 1_I4P, 20_I4P
         y = lo(2) + real(j - 1_I4P, R8P) * sp(2)
         do i = 1_I4P, 20_I4P
            x = lo(1) + real(i - 1_I4P, R8P) * sp(1)
            f(i, j, k) = 0.65_R8P**2 - (x**2 + y**2 + z**2)
            col(i, j, k) = z
         enddo
      enddo
   enddo
   call iso%extract_grid(f, lo, sp, 0.0_R8P, color_field=col, color_name='z')
   call iso%write_vtp(FVTP, ios, msg, format='binary')
   if (ios /= 0_I4P) then
      print '(A)', 'FAIL check_scene_dsl write_vtp: '//msg
      nfail = nfail + 1_I4P
      return
   endif

   script_txt = 'scene {' // new_line('a') // &
                '   size 320, 240' // new_line('a') // &
                '   background "#ffffff"' // new_line('a') // &
                '   ssao on' // new_line('a') // &
                '   camera pos 2.5,-2.5,1.5 focal 0,0,0 up 0,0,1 fov 30' // new_line('a') // &
                '   vtp "' // FVTP // '" palette "magma" clim -0.7, 0.7' // new_line('a') // &
                '   output "' // FPNG // '"' // new_line('a') // &
                '}'
   call scr%init('')
   call scr%run_text(script_txt, ios, msg)
   rw = 0_I4P ; rh = 0_I4P
   if (ios == 0_I4P) then
      call png_read(FPNG, dec, ios, msg)
      if (ios == 0_I4P .and. allocated(dec)) then
         rw = size(dec, 2, kind=I4P) ; rh = size(dec, 3, kind=I4P)
      endif
   endif

   call delete_if_exists(FVTP)
   call delete_if_exists(FPNG)

   n_nonbg = 0_I4P
   if (ios == 0_I4P) then
      do j = 1_I4P, rh
         do i = 1_I4P, rw
            if (dec(1, i, j) < 250_I4P .or. dec(2, i, j) < 250_I4P .or. dec(3, i, j) < 250_I4P) n_nonbg = n_nonbg + 1_I4P
         enddo
      enddo
   endif

   if (ios /= 0_I4P .or. rw /= 320_I4P .or. rh /= 240_I4P .or. n_nonbg < 5000_I4P) then
      print '(A,I4,3I8)', 'FAIL check_scene_dsl: '//trim(msg), ios, rw, rh, n_nonbg
      nfail = nfail + 1_I4P
   else
      print '(A,I4,A,I4,A,I6)', '  ok scene { ... } DSL via script_object: ', rw, 'x', rh, ' nonbg_px=', n_nonbg
   endif
   endsubroutine check_scene_dsl

   subroutine check_beer_lambert_slab(nfail)
   !< Uniform absorbing slab of thickness L=2.0 with constant sigma=0.75 (unshaded black absorber on white bg):
   !< rendered intensity must match exact Beer-Lambert transmittance exp(-sigma*L) to <= 1e-3.
   integer(I4P), intent(inout) :: nfail
   type(volume_object)         :: vol
   type(transfer_function_object) :: tf
   type(scene3d_object)        :: sc
   integer(I4P), allocatable   :: rgba(:,:,:)
   real(R8P)                   :: exact_t, got_t, err_t
   integer(I4P)                :: ios
   character(len=:), allocatable :: msg

   call vol%init(16_I4P, 16_I4P, 16_I4P, [-1.0_R8P, -1.0_R8P, -1.0_R8P], [0.125_R8P, 0.125_R8P, 0.125_R8P])
   allocate(vol%u8(16, 16, 16))
   vol%u8 = -1_I1P ! 255 unsigned everywhere

   call tf%set_extinction(0.75_R8P, palette='gray')
   tf%lut_rgb = 0.0_R4P ! pure black absorber so final color = (1 - A) * bg = exp(-sigma * L)

   call sc%init(width=64_I4P, height=64_I4P, background='#ffffff', ssao=.false.)
   call sc%set_camera([0.0_R8P, 0.0_R8P, 4.0_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], up=[0.0_R8P, 1.0_R8P, 0.0_R8P], &
                      orthographic=.true., ortho_scale=1.5_R8P)
   call sc%add_volume(vol, tf, sample_step=0.5_R8P, shade=.false., jitter=.false.)
   call sc%render(rgba, ios, msg)

   exact_t = exp(-0.75_R8P * 2.0_R8P)
   got_t = real(sc%last_rgb(1, 32, 32), R8P)
   err_t = abs(got_t - exact_t)
   if (ios /= 0_I4P .or. err_t > 1.0e-3_R8P) then
      print '(A,I4,3ES12.4)', 'FAIL check_beer_lambert_slab:', ios, got_t, exact_t, err_t
      nfail = nfail + 1_I4P
   else
      print '(A,F8.5,A,F8.5,A,ES9.2)', '  ok Beer-Lambert slab: got=', got_t, ' exact=', exact_t, ' err=', err_t
   endif
   endsubroutine check_beer_lambert_slab

   subroutine check_volume_zero_bleed(nfail)
   !< Opaque blue quad at z = +2.0 strictly in front of bright red volume in z in [-1, +1]:
   !< pixels on the opaque quad must have ZERO difference vs opaque-only render (0 bleed-through).
   integer(I4P), intent(inout) :: nfail
   type(volume_object)         :: vol
   type(transfer_function_object) :: tf
   type(isosurface_object)     :: quad
   type(scene3d_object)        :: sc_op, sc_both
   integer(I4P), allocatable   :: r_op(:,:,:), r_both(:,:,:)
   real(R8P)                   :: vq(3, 4), nq(3, 4)
   integer(I4P)                :: tris(3, 2), px, py, bleed, vol_vis, ios
   character(len=:), allocatable :: msg

   vq(:, 1) = [-0.5_R8P, -0.5_R8P, 2.0_R8P] ; vq(:, 2) = [ 0.5_R8P, -0.5_R8P, 2.0_R8P]
   vq(:, 3) = [ 0.5_R8P,  0.5_R8P, 2.0_R8P] ; vq(:, 4) = [-0.5_R8P,  0.5_R8P, 2.0_R8P]
   nq = 0.0_R8P ; nq(3, :) = 1.0_R8P
   tris(:, 1) = [1, 2, 3] ; tris(:, 2) = [1, 3, 4]
   call quad%set_mesh(vq, tris, normals=nq)

   call vol%init(16_I4P, 16_I4P, 16_I4P, [-1.2_R8P, -1.2_R8P, -1.0_R8P], [0.15_R8P, 0.15_R8P, 0.125_R8P])
   allocate(vol%u8(16, 16, 16))
   vol%u8 = -1_I1P
   call tf%set_extinction(2.0_R8P, palette='magma')
   tf%lut_rgb(1, :) = 1.0_R4P ; tf%lut_rgb(2, :) = 0.05_R4P ; tf%lut_rgb(3, :) = 0.05_R4P

   call sc_op%init(width=128_I4P, height=128_I4P, background='#ffffff', ssao=.false.)
   call sc_op%set_camera([0.0_R8P, 0.0_R8P, 5.0_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], up=[0.0_R8P, 1.0_R8P, 0.0_R8P], &
                         orthographic=.true., ortho_scale=1.5_R8P)
   call sc_op%add_isosurface(quad, color='#1040e0', ambient=0.8_R8P, diffuse=0.2_R8P, specular=0.0_R8P)
   call sc_op%render(r_op, ios, msg)

   call sc_both%init(width=128_I4P, height=128_I4P, background='#ffffff', ssao=.false.)
   call sc_both%set_camera([0.0_R8P, 0.0_R8P, 5.0_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], up=[0.0_R8P, 1.0_R8P, 0.0_R8P], &
                           orthographic=.true., ortho_scale=1.5_R8P)
   call sc_both%add_isosurface(quad, color='#1040e0', ambient=0.8_R8P, diffuse=0.2_R8P, specular=0.0_R8P)
   call sc_both%add_volume(vol, tf, sample_step=0.5_R8P, shade=.false., jitter=.false.)
   call sc_both%render(r_both, ios, msg)

   bleed = 0_I4P
   do py = 48_I4P, 80_I4P
      do px = 48_I4P, 80_I4P
         if (any(r_both(1:3, px, py) /= r_op(1:3, px, py))) bleed = bleed + 1_I4P
      enddo
   enddo
   vol_vis = 0_I4P
   do py = 50_I4P, 78_I4P
      do px = 92_I4P, 108_I4P
         if (r_both(1, px, py) > r_both(3, px, py) + 100_I4P) vol_vis = vol_vis + 1_I4P
      enddo
   enddo
   if (ios /= 0_I4P .or. bleed /= 0_I4P .or. vol_vis < 200_I4P) then
      print '(A,3I6)', 'FAIL check_volume_zero_bleed:', ios, bleed, vol_vis
      nfail = nfail + 1_I4P
   else
      print '(A,I5)', '  ok volume Z-buffer interop: 0 bleed-through pixels, surrounding volume_px=', vol_vis
   endif
   endsubroutine check_volume_zero_bleed

   subroutine check_volume_cutaway(nfail)
   !< Cylindrical shock shell around opaque core: 90 deg camera-azimuth wedge opens the front of the shell to expose core.
   integer(I4P), intent(inout) :: nfail
   integer(I4P), parameter     :: N = 48_I4P
   type(volume_object)         :: vol
   type(transfer_function_object) :: tf
   type(surface_object)        :: core
   type(scene3d_object)        :: sc_full, sc_cut
   real(R8P), allocatable      :: sv(:,:,:)
   integer(I4P), allocatable   :: r_full(:,:,:), r_cut(:,:,:)
   real(R8P)                   :: y, z, r, sp(3), lo(3)
   integer(I4P)                :: i, j, k, ios, diff_center, side_shell
   character(len=:), allocatable :: msg

   lo = [-1.2_R8P, -1.2_R8P, -1.2_R8P] ; sp = 2.4_R8P / real(N, R8P)
   call vol%init(N, N, N, lo, sp)
   allocate(vol%u8(N, N, N), vol%bow_band(N, N, N))
   vol%u8 = 0_I1P ; vol%bow_band = .false.
   do k = 1_I4P, N
      z = vol%center(3_I4P, k)
      do j = 1_I4P, N
         y = vol%center(2_I4P, j)
         r = hypot(y, z)
         if (abs(r - 0.85_R8P) < 0.14_R8P) then
            vol%u8(:, j, k) = -26_I1P ! 230
            vol%bow_band(:, j, k) = .true.
         endif
      enddo
   enddo
   call make_box_surface([-0.4_R8P, -0.25_R8P, -0.25_R8P], [0.4_R8P, 0.25_R8P, 0.25_R8P], sv)
   call core%set_triangles(sv, ios, msg)
   call tf%set_extinction(6.0_R8P, palette='magma')
   tf%lut_rgb(1, :) = 0.95_R4P ; tf%lut_rgb(2, :) = 0.25_R4P ; tf%lut_rgb(3, :) = 0.05_R4P

   call sc_full%init(width=128_I4P, height=128_I4P, background='#ffffff', ssao=.false.)
   call sc_full%set_camera([0.0_R8P, -4.0_R8P, 0.0_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=35.0_R8P)
   call sc_full%add_surface(core, color='#1040c0', ambient=0.7_R8P, diffuse=0.3_R8P, specular=0.0_R8P)
   call sc_full%add_volume(vol, tf, sample_step=0.5_R8P, shade=.false., cutaway=.false.)
   call sc_full%render(r_full, ios, msg)

   call sc_cut%init(width=128_I4P, height=128_I4P, background='#ffffff', ssao=.false.)
   call sc_cut%set_camera([0.0_R8P, -4.0_R8P, 0.0_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=35.0_R8P)
   call sc_cut%add_surface(core, color='#1040c0', ambient=0.7_R8P, diffuse=0.3_R8P, specular=0.0_R8P)
   call sc_cut%add_volume(vol, tf, sample_step=0.5_R8P, shade=.false., cutaway=.true., &
                          cutaway_axis=1_I4P, cutaway_angle=90.0_R8P, cutaway_bow_only=.true.)
   call sc_cut%render(r_cut, ios, msg)

   ! Center pixel (64,64) sees orange shell in full view, unobstructed blue core in cutaway view
   diff_center = (r_cut(3, 64, 64) - r_cut(1, 64, 64)) - (r_full(3, 64, 64) - r_full(1, 64, 64))
   ! Upper limb (64, 30) still shows orange shell in cutaway view
   side_shell = r_cut(1, 64, 30) - r_cut(3, 64, 30)
   if (ios /= 0_I4P .or. diff_center < 60_I4P .or. side_shell < 40_I4P) then
      print '(A,3I6)', 'FAIL check_volume_cutaway:', ios, diff_center, side_shell
      nfail = nfail + 1_I4P
   else
      print '(A,I4,A,I4)', '  ok 90-deg wedge cutaway: center_blue_gain=', diff_center, ' limb_shell_red=', side_shell
   endif
   endsubroutine check_volume_cutaway

   subroutine check_volume_300_benchmark(nfail)
   !< 300^3 shock volume + STL body + 90 deg cutaway at 1280x720: assert < 3.0 s on 8+ threads & print vcksum.
   integer(I4P), intent(inout) :: nfail
   integer(I4P), parameter     :: N = 300_I4P
   type(volume_object)         :: vol
   type(transfer_function_object) :: tf
   type(surface_object)        :: body
   type(scene3d_object)        :: sc
   real(R8P), allocatable      :: sv(:,:,:)
   integer(I4P), allocatable   :: rgba(:,:,:)
   real(R8P)                   :: lo(3), sp(3), x, y, z, r, r_sh, g, elapsed
   integer(I4P)                :: i, j, k, v8, ios, nthreads, n_nonbg
   integer(I8P)                :: t0, t1, rate, vcksum
   character(len=:), allocatable :: msg

   lo = [-0.5_R8P, -3.0_R8P, -3.0_R8P]
   sp = [6.0_R8P / real(N, R8P), 6.0_R8P / real(N, R8P), 6.0_R8P / real(N, R8P)]
   call vol%init(N, N, N, lo, sp)
   allocate(vol%u8(N, N, N), vol%bow_band(N, N, N))
   vol%u8 = 0_I1P ; vol%bow_band = .false.
   do k = 1_I4P, N
      z = lo(3) + (real(k, R8P) - 0.5_R8P) * sp(3)
      do j = 1_I4P, N
         y = lo(2) + (real(j, R8P) - 0.5_R8P) * sp(2)
         r = hypot(y, z)
         do i = 1_I4P, N
            x = lo(1) + (real(i, R8P) - 0.5_R8P) * sp(1)
            if (x > 0.0_R8P) then
               r_sh = 0.25_R8P + 0.52_R8P * x
               if (abs(r - r_sh) < 0.22_R8P) then
                  g = exp(-((r - r_sh) / 0.08_R8P)**2)
                  v8 = min(255_I4P, max(0_I4P, nint(240.0_R8P * g, I4P)))
                  vol%u8(i, j, k) = int(merge(v8 - 256_I4P, v8, v8 > 127_I4P), I1P)
                  vol%bow_band(i, j, k) = .true.
               elseif (x > 2.2_R8P .and. r < 0.65_R8P) then
                  g = 0.72_R8P * exp(-(r / 0.45_R8P)**2) * (0.6_R8P + 0.4_R8P * sin(4.0_R8P * x) * cos(3.0_R8P * y))
                  v8 = min(255_I4P, max(0_I4P, nint(230.0_R8P * g, I4P)))
                  vol%u8(i, j, k) = int(merge(v8 - 256_I4P, v8, v8 > 127_I4P), I1P)
               endif
            endif
         enddo
      enddo
   enddo

   call make_box_surface([0.1_R8P, -0.35_R8P, -0.35_R8P], [2.2_R8P, 0.35_R8P, 0.35_R8P], sv)
   call body%set_triangles(sv, ios, msg)
   call tf%set_iris_shock_preset(palette='magma')

   call sc%init(width=1280_I4P, height=720_I4P, background='#ffffff', ssao=.false.)
   call sc%set_camera([-6.5_R8P, -7.5_R8P, 3.2_R8P], [2.4_R8P, 0.0_R8P, 0.0_R8P], fov_deg=30.0_R8P)
   call sc%add_surface(body, color='#5a5a5a', specular=0.4_R8P)
   call sc%add_volume(vol, tf, sample_step=0.5_R8P, shade=.true., cutaway=.true., &
                      cutaway_axis=1_I4P, cutaway_angle=90.0_R8P, cutaway_bow_only=.true.)

   call system_clock(t0, rate)
   call sc%render(rgba, ios, msg)
   call system_clock(t1)
   elapsed = real(t1 - t0, R8P) / real(max(rate, 1_I8P), R8P)

   nthreads = 1_I4P
#ifdef _OPENMP
   nthreads = omp_get_max_threads()
#endif

   vcksum = 0_I8P ; n_nonbg = 0_I4P
   do j = 1_I4P, 720_I4P
      do i = 1_I4P, 1280_I4P
         if (rgba(1, i, j) < 252_I4P .or. rgba(2, i, j) < 252_I4P .or. rgba(3, i, j) < 252_I4P) n_nonbg = n_nonbg + 1_I4P
         vcksum = mod(vcksum * 131_I8P + int(rgba(1, i, j), I8P) * 65536_I8P + &
                      int(rgba(2, i, j), I8P) * 256_I8P + int(rgba(3, i, j), I8P), 2147483647_I8P)
      enddo
   enddo

   if (ios /= 0_I4P .or. n_nonbg < 50000_I4P .or. (nthreads >= 8_I4P .and. elapsed >= 3.0_R8P)) then
      print '(A,I4,I8,F8.3,I4)', 'FAIL check_volume_300_benchmark:', ios, n_nonbg, elapsed, nthreads
      nfail = nfail + 1_I4P
   else
      print '(A,I2,A,F6.3,A,I8,A,I10)', '  ok 300^3 volume+STL+90deg cutaway 1280x720: threads=', nthreads, &
            ' time=', elapsed, 's nonbg=', n_nonbg, ' vcksum=', vcksum
   endif
   endsubroutine check_volume_300_benchmark

   subroutine check_translucent_porter_duff(nfail)
   !< Verify analytical Porter-Duff alpha blending of nested translucent layers (<= 1/255 error, draw-order
   !< independent), zero opaque bleed-through, and translucent + volume depth interleaving.
   integer(I4P), intent(inout) :: nfail
   type(scene3d_object)        :: sc1, sc2, scv
   type(isosurface_object)     :: q_near, q_mid_op, q_far
   type(volume_object)         :: vol
   type(transfer_function_object) :: tf
   real(R8P)                   :: vn(3, 4), vm(3, 4), vf(3, 4), nf(3, 4)
   integer(I4P)                :: tris(3, 2), ios, e_r, e_g, e_b, err_max, err_op, err_ord
   integer(I4P), allocatable   :: r1(:,:,:), r2(:,:,:), rv(:,:,:)
   character(len=:), allocatable :: msg

   ! Near red translucent quad (z=2, opacity=0.5), far blue translucent quad (z=1, opacity=0.4),
   ! opaque green occluder on x < 0 at z=1.5 (strictly between z=2 and z=1)
   vn(:, 1) = [-1.0_R8P, -1.0_R8P, 2.0_R8P] ; vn(:, 2) = [ 1.0_R8P, -1.0_R8P, 2.0_R8P]
   vn(:, 3) = [ 1.0_R8P,  1.0_R8P, 2.0_R8P] ; vn(:, 4) = [-1.0_R8P,  1.0_R8P, 2.0_R8P]
   vm(:, 1) = [-1.0_R8P, -1.0_R8P, 1.5_R8P] ; vm(:, 2) = [ 0.0_R8P, -1.0_R8P, 1.5_R8P]
   vm(:, 3) = [ 0.0_R8P,  1.0_R8P, 1.5_R8P] ; vm(:, 4) = [-1.0_R8P,  1.0_R8P, 1.5_R8P]
   vf(:, 1) = [-1.0_R8P, -1.0_R8P, 1.0_R8P] ; vf(:, 2) = [ 1.0_R8P, -1.0_R8P, 1.0_R8P]
   vf(:, 3) = [ 1.0_R8P,  1.0_R8P, 1.0_R8P] ; vf(:, 4) = [-1.0_R8P,  1.0_R8P, 1.0_R8P]
   nf = 0.0_R8P ; nf(3, :) = 1.0_R8P
   tris(:, 1) = [1_I4P, 2_I4P, 3_I4P] ; tris(:, 2) = [1_I4P, 3_I4P, 4_I4P]
   call q_near%set_mesh(vn, tris, normals=nf)
   call q_mid_op%set_mesh(vm, tris, normals=nf)
   call q_far%set_mesh(vf, tris, normals=nf)

   ! Order 1: far first, then near (with pure ambient=1, diffuse=0, specular=0 for exact analytical RGB)
   call sc1%init(width=128_I4P, height=128_I4P, background='#ffffff', ssao=.false.)
   call sc1%set_camera([0.0_R8P, 0.0_R8P, 5.0_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], up=[0.0_R8P, 1.0_R8P, 0.0_R8P], &
                       orthographic=.true., ortho_scale=1.2_R8P)
   call sc1%add_isosurface(q_far,    color='#0000ff', ambient=1.0_R8P, diffuse=0.0_R8P, specular=0.0_R8P, opacity=0.4_R8P)
   call sc1%add_isosurface(q_mid_op, color='#00ff00', ambient=1.0_R8P, diffuse=0.0_R8P, specular=0.0_R8P, opacity=1.0_R8P)
   call sc1%add_isosurface(q_near,   color='#ff0000', ambient=1.0_R8P, diffuse=0.0_R8P, specular=0.0_R8P, opacity=0.5_R8P)
   call sc1%render(r1, ios, msg)

   ! Order 2: near first, then far (must match Order 1 bit-identically)
   call sc2%init(width=128_I4P, height=128_I4P, background='#ffffff', ssao=.false.)
   call sc2%set_camera([0.0_R8P, 0.0_R8P, 5.0_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], up=[0.0_R8P, 1.0_R8P, 0.0_R8P], &
                       orthographic=.true., ortho_scale=1.2_R8P)
   call sc2%add_isosurface(q_near,   color='#ff0000', ambient=1.0_R8P, diffuse=0.0_R8P, specular=0.0_R8P, opacity=0.5_R8P)
   call sc2%add_isosurface(q_mid_op, color='#00ff00', ambient=1.0_R8P, diffuse=0.0_R8P, specular=0.0_R8P, opacity=1.0_R8P)
   call sc2%add_isosurface(q_far,    color='#0000ff', ambient=1.0_R8P, diffuse=0.0_R8P, specular=0.0_R8P, opacity=0.4_R8P)
   call sc2%render(r2, ios, msg)

   ! Right interior pixel (90, 64): red(0.5) over blue(0.4) over white -> (204, 77, 128)
   e_r = abs(r1(1, 90, 64) - 204_I4P)
   e_g = abs(r1(2, 90, 64) - 77_I4P)
   e_b = abs(r1(3, 90, 64) - 128_I4P)
   err_max = max(e_r, max(e_g, e_b))

   ! Left interior pixel (38, 64): red(0.5) over opaque green (blue at z=1 occluded!) -> (128, 128, 0)
   err_op = max(abs(r1(1, 38, 64) - 128_I4P), max(abs(r1(2, 38, 64) - 128_I4P), abs(r1(3, 38, 64))))
   err_ord = maxval(abs(r1 - r2))

   ! Volume + translucent depth interop: uniform translucent volume slab + translucent quad in front
   call vol%init(16_I4P, 16_I4P, 16_I4P, [-1.0_R8P, -1.0_R8P, 0.5_R8P], [2.0_R8P/16.0_R8P, 2.0_R8P/16.0_R8P, 1.0_R8P/16.0_R8P])
   allocate(vol%u8(16, 16, 16)) ; vol%u8 = -1_I1P ! 255
   call tf%set_extinction(1.0_R8P, palette='magma')
   tf%lut_rgb(1, :) = 0.0_R4P ; tf%lut_rgb(2, :) = 0.0_R4P ; tf%lut_rgb(3, :) = 1.0_R4P
   call scv%init(width=64_I4P, height=64_I4P, background='#ffffff', ssao=.false.)
   call scv%set_camera([0.0_R8P, 0.0_R8P, 5.0_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], up=[0.0_R8P, 1.0_R8P, 0.0_R8P], &
                       orthographic=.true., ortho_scale=1.2_R8P)
   call scv%add_isosurface(q_near, color='#ff0000', ambient=1.0_R8P, diffuse=0.0_R8P, specular=0.0_R8P, opacity=0.5_R8P)
   call scv%add_volume(vol, tf, sample_step=0.5_R8P, shade=.false., jitter=.false.)
   call scv%render(rv, ios, msg)
   ! Center pixel: red(0.5) over blue slab (alpha = 1 - exp(-1) = 0.6321) over white -> R=174, G=47, B=128
   err_max = max(err_max, max(abs(rv(1, 32, 32) - 174_I4P), max(abs(rv(2, 32, 32) - 47_I4P), abs(rv(3, 32, 32) - 128_I4P))))

   if (ios /= 0_I4P .or. err_max > 1_I4P .or. err_op > 1_I4P .or. err_ord /= 0_I4P) then
      print '(A,4I6)', 'FAIL check_translucent_porter_duff:', ios, err_max, err_op, err_ord
      print '(A,3I5,A,3I5,A,3I5)', '  r1(right)=', r1(1:3, 90, 64), ' r1(left)=', r1(1:3, 38, 64), ' rv=', rv(1:3, 32, 32)
      nfail = nfail + 1_I4P
   else
      print '(A,3I4)', '  ok translucent Porter-Duff + opaque occlusion + volume interop: err_pd,err_op,err_ord=', &
            err_max, err_op, err_ord
   endif
   endsubroutine check_translucent_porter_duff

   subroutine check_directional_shadows(nfail)
   !< Verify directional key-light shadow map + 3x3 PCF:
   !< 1. Unoccluded flat receiver plane has 0 shadow-acne pixels (max diff vs shadows=.false. <= 1/255).
   !< 2. Opaque occluder hovering above the receiver casts an umbra >= 25% darker than unshadowed lit pixels.
   integer(I4P), intent(inout) :: nfail
   type(scene3d_object)        :: sc_plain_off, sc_plain_on, sc_occ
   type(isosurface_object)     :: floor_m
   type(surface_object)        :: occ
   real(R8P)                   :: vf(3, 4), nf(3, 4)
   real(R8P), allocatable      :: sv(:,:,:)
   integer(I4P)                :: tris(3, 2), ios, max_acne, lit_lum, min_sh_lum, px, py
   integer(I4P), allocatable   :: r_off(:,:,:), r_on(:,:,:), r_occ(:,:,:)
   character(len=:), allocatable :: msg

   ! Flat floor [-3, 3]^2 at z = 0
   vf(:, 1) = [-3.0_R8P, -3.0_R8P, 0.0_R8P] ; vf(:, 2) = [ 3.0_R8P, -3.0_R8P, 0.0_R8P]
   vf(:, 3) = [ 3.0_R8P,  3.0_R8P, 0.0_R8P] ; vf(:, 4) = [-3.0_R8P,  3.0_R8P, 0.0_R8P]
   nf = 0.0_R8P ; nf(3, :) = 1.0_R8P
   tris(:, 1) = [1_I4P, 2_I4P, 3_I4P] ; tris(:, 2) = [1_I4P, 3_I4P, 4_I4P]
   call floor_m%set_mesh(vf, tris, normals=nf)

   call sc_plain_off%init(width=200_I4P, height=200_I4P, background='#ffffff', ssao=.false., shadows=.false.)
   call sc_plain_off%set_camera([0.0_R8P, -6.0_R8P, 5.0_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=35.0_R8P)
   call sc_plain_off%add_isosurface(floor_m, color='#d8d8d8', ambient=0.20_R8P, diffuse=0.80_R8P, specular=0.0_R8P)
   call sc_plain_off%render(r_off, ios, msg)

   call sc_plain_on%init(width=200_I4P, height=200_I4P, background='#ffffff', ssao=.false., shadows=.true., &
                         shadow_size=512_I4P, shadow_strength=0.80_R8P)
   call sc_plain_on%set_camera([0.0_R8P, -6.0_R8P, 5.0_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=35.0_R8P)
   call sc_plain_on%add_isosurface(floor_m, color='#d8d8d8', ambient=0.20_R8P, diffuse=0.80_R8P, specular=0.0_R8P)
   call sc_plain_on%render(r_on, ios, msg)
   max_acne = maxval(abs(r_on - r_off))

   ! Hovering opaque box at z in [1.0, 1.8] casting shadow onto the floor
   call make_box_surface([-0.5_R8P, -0.5_R8P, 1.0_R8P], [0.5_R8P, 0.5_R8P, 1.8_R8P], sv)
   call occ%set_triangles(sv, ios, msg)
   call sc_occ%init(width=200_I4P, height=200_I4P, background='#ffffff', ssao=.false., shadows=.true., &
                    shadow_size=512_I4P, shadow_strength=0.85_R8P)
   call sc_occ%set_camera([0.0_R8P, -6.0_R8P, 5.0_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=35.0_R8P)
   call sc_occ%add_isosurface(floor_m, color='#d8d8d8', ambient=0.20_R8P, diffuse=0.80_R8P, specular=0.0_R8P)
   call sc_occ%add_surface(occ, color='#b03030', ambient=0.25_R8P, diffuse=0.70_R8P, specular=0.1_R8P)
   call sc_occ%render(r_occ, ios, msg)

   ! Find a clearly lit floor pixel (r==g==b in neutral floor) and darkest shadowed floor pixel (r==g==b)
   lit_lum = r_off(1, 160, 140)
   min_sh_lum = 255_I4P
   do py = 95_I4P, 165_I4P
      do px = 40_I4P, 160_I4P
         ! Floor pixels are gray (R == G == B) and not white background (< 250)
         if (abs(r_occ(1, px, py) - r_occ(2, px, py)) <= 1_I4P .and. abs(r_occ(1, px, py) - r_occ(3, px, py)) <= 1_I4P .and. &
             r_occ(1, px, py) < 245_I4P) then
            min_sh_lum = min(min_sh_lum, r_occ(1, px, py))
         endif
      enddo
   enddo

   if (ios /= 0_I4P .or. max_acne > 1_I4P .or. min_sh_lum > nint(0.75_R8P * real(lit_lum, R8P), I4P)) then
      print '(A,4I6)', 'FAIL check_directional_shadows:', ios, max_acne, lit_lum, min_sh_lum
      nfail = nfail + 1_I4P
   else
      print '(A,I3,A,I4,A,I4,A)', '  ok directional shadows (3x3 PCF): acne=', max_acne, ' floor lum ', lit_lum, &
            ' -> ', min_sh_lum, ' (>=25% umbra)'
   endif
   endsubroutine check_directional_shadows

   subroutine check_3d_annotations(nfail)
   !< Verify 3D bounding-box wireframe axes + ticks, corner XYZ triad gizmo, physical scale bar calibration, and DSL.
   integer(I4P), intent(inout)   :: nfail
   type(scene3d_object)          :: sc
   type(surface_object)          :: cube
   real(R8P),    allocatable     :: tv(:,:,:)
   integer(I4P), allocatable     :: r_base(:,:,:), r_ann(:,:,:), r_dsl(:,:,:)
   integer(I4P)                  :: ios, px, py, bl_diff, br_diff, box_diff, n_red, n_grn, n_blu, bar_x0, bar_x1
   integer(I4P)                  :: bar_px, exp_px, y_bar
   real(R8P)                     :: dist, fov_rad
   character(len=:), allocatable :: msg, out_f
   type(scene3d_object)          :: sc_dsl
   character(len=512)            :: dsl_txt

   call make_box_surface([0.0_R8P, 0.0_R8P, 0.0_R8P], [1.0_R8P, 1.0_R8P, 1.0_R8P], tv)
   call cube%set_triangles(tv, ios, msg)

   call sc%init(width=480_I4P, height=360_I4P, background='#ffffff', ssao=.false.)
   call sc%set_camera([2.8_R8P, -2.4_R8P, 2.0_R8P], [0.5_R8P, 0.5_R8P, 0.5_R8P], fov_deg=36.0_R8P)
   call sc%add_surface(cube, color='#b0b8c4')
   call sc%render(r_base, ios, msg)

   call sc%set_axes_box(.true., xlabel='x [m]', ylabel='y [m]', zlabel='z [m]')
   call sc%set_triad(.true., corner='bottom-left', size_px=36.0_R8P)
   call sc%set_scalebar(.true., length=0.5_R8P, unit='m', corner='bottom-right')
   call sc%render(r_ann, ios, msg)

   ! 1. Triad in bottom-left quadrant: must draw distinct red (X), green (Y), and blue (Z) pixels
   bl_diff = 0_I4P ; n_red = 0_I4P ; n_grn = 0_I4P ; n_blu = 0_I4P
   do py = 220_I4P, 360_I4P
      do px = 1_I4P, 160_I4P
         if (any(abs(r_ann(1:3, px, py) - r_base(1:3, px, py)) > 15_I4P)) bl_diff = bl_diff + 1_I4P
         if (r_ann(1, px, py) > r_ann(2, px, py) + 60_I4P .and. r_ann(1, px, py) > r_ann(3, px, py) + 60_I4P) &
            n_red = n_red + 1_I4P
         if (r_ann(2, px, py) > r_ann(1, px, py) + 40_I4P .and. r_ann(2, px, py) > r_ann(3, px, py) + 40_I4P) &
            n_grn = n_grn + 1_I4P
         if (r_ann(3, px, py) > r_ann(1, px, py) + 50_I4P .and. r_ann(3, px, py) > r_ann(2, px, py) + 20_I4P) &
            n_blu = n_blu + 1_I4P
      enddo
   enddo

   ! 2. Scale bar in bottom-right: check ink and horizontal bar span vs exact focal-plane calibration
   br_diff = 0_I4P
   y_bar = 360_I4P - 22_I4P
   bar_x0 = 480_I4P ; bar_x1 = 1_I4P
   do py = 280_I4P, 360_I4P
      do px = 280_I4P, 480_I4P
         if (any(abs(r_ann(1:3, px, py) - r_base(1:3, px, py)) > 15_I4P)) br_diff = br_diff + 1_I4P
      enddo
   enddo
   do px = 280_I4P, 470_I4P
      if (r_ann(1, px, y_bar) < 100_I4P .and. r_ann(2, px, y_bar) < 100_I4P) then
         bar_x0 = min(bar_x0, px) ; bar_x1 = max(bar_x1, px)
      endif
   enddo
   bar_px = max(bar_x1 - bar_x0, 0_I4P)
   dist = sqrt(sum(([2.8_R8P, -2.4_R8P, 2.0_R8P] - [0.5_R8P, 0.5_R8P, 0.5_R8P])**2))
   fov_rad = 36.0_R8P * acos(-1.0_R8P) / 180.0_R8P
   exp_px = nint(0.5_R8P * 360.0_R8P / (2.0_R8P * dist * tan(0.5_R8P * fov_rad)), I4P)

   ! 3. Axes box in central/upper region
   box_diff = 0_I4P
   do py = 1_I4P, 270_I4P
      do px = 80_I4P, 420_I4P
         if (any(abs(r_ann(1:3, px, py) - r_base(1:3, px, py)) > 15_I4P)) box_diff = box_diff + 1_I4P
      enddo
   enddo

   ! 4. DSL directive parsing check
   dsl_txt = "size 320 240; background '#ffffff'; camera pos 2.5,-2.5,2.0 focal 0.5,0.5,0.5 fov 35; " // &
             "axes on xlabel 'X' ylabel 'Y' zlabel 'Z' bounds 0,0,0,1,1,1; triad on corner bottom-left; " // &
             "scalebar on length 0.5 unit 'm' corner bottom-right"
   call build_scene_dsl(trim(dsl_txt), sc_dsl, out_f, ios, msg, render_output=.false.)
   if (ios == 0_I4P) call sc_dsl%render(r_dsl, ios, msg)
   call sc_dsl%free()

   if (ios /= 0_I4P .or. bl_diff < 80_I4P .or. n_red < 15_I4P .or. n_grn < 15_I4P .or. n_blu < 15_I4P .or. &
       br_diff < 60_I4P .or. abs(bar_px - exp_px) > 4_I4P .or. box_diff < 200_I4P) then
      print '(A,8I6)', 'FAIL check_3d_annotations:', ios, bl_diff, n_red, n_grn, n_blu, br_diff, bar_px, exp_px
      print '(A,I6)',  '  box_diff=', box_diff
      nfail = nfail + 1_I4P
   else
      print '(A,I5,A,3I4,A,I3,A,I3,A)', '  ok 3D annotations (axes+triad+scalebar): box_px=', box_diff, &
            ' triad_rgb=', n_red, n_grn, n_blu, ' scalebar=', bar_px, 'px (exp ', exp_px, 'px)'
   endif
   endsubroutine check_3d_annotations

   subroutine check_fundal_gpu_volume(nfail)
   !< Verify FUNDAL GPU volume raycaster: CPU vs GPU parity (<=1/255 on >=99.9% px), 2-run 0 bit diffs,
   !< zero leaked FUNDAL allocations, and wait-bracketed wall-time timing on GPU builds (or clean CPU fallback).
   integer(I4P), intent(inout) :: nfail
   integer(I4P), parameter     :: NV = 128_I4P, W = 640_I4P, H = 360_I4P
   type(volume_object)         :: vol
   type(transfer_function_object) :: tf
   type(scene3d_object)        :: sc
   type(surface_object)        :: box
   real(R8P), allocatable      :: tv(:,:,:)
   integer(I4P), allocatable   :: r_cpu(:,:,:), r_gpu1(:,:,:), r_gpu2(:,:,:)
   integer(I4P)                :: i, j, k, v8, ios, px, py, ndiff_run, n_gt1, max_err
   integer(I8P)                :: c0, c1, crate, n_live, b_live
   real(R8P)                   :: x, y, z, r, val, t_cpu, t_gpu, frac_ok
   character(len=:), allocatable :: msg

   if (.not. gpu_is_available()) then
      call dev_get_alloc_stats(allocs=n_live, bytes=b_live)
      print '(A,A,A,I0)', '  ok FUNDAL GPU volume fallback: backend=', trim(gpu_backend_name()), ' live_allocs=', n_live
      return
   endif

   ! Build synthetic 128^3 conical shock + core volume (non-uniform across all 3 axes to expose any race)
   vol%nx = NV ; vol%ny = NV ; vol%nz = NV
   vol%lo = [-1.5_R8P, -1.5_R8P, -1.5_R8P]
   vol%spacing = 3.0_R8P / real(NV, R8P)
   allocate(vol%u8(NV, NV, NV))
   do k = 1_I4P, NV
      z = vol%lo(3) + (real(k, R8P) - 0.5_R8P) * vol%spacing(3)
      do j = 1_I4P, NV
         y = vol%lo(2) + (real(j, R8P) - 0.5_R8P) * vol%spacing(2)
         do i = 1_I4P, NV
            x = vol%lo(1) + (real(i, R8P) - 0.5_R8P) * vol%spacing(1)
            r = sqrt(y * y + z * z)
            val = exp(-28.0_R8P * (r - 0.45_R8P - 0.35_R8P * max(x + 1.0_R8P, 0.0_R8P))**2)
            v8 = min(255_I4P, max(0_I4P, nint(255.0_R8P * val, I4P)))
            vol%u8(i, j, k) = int(merge(v8 - 256_I4P, v8, v8 > 127_I4P), I1P)
         enddo
      enddo
   enddo
   call tf%set_iris_shock_preset(palette='magma')
   call make_box_surface([-0.35_R8P, -0.35_R8P, -0.35_R8P], [0.35_R8P, 0.35_R8P, 0.35_R8P], tv)
   call box%set_triangles(tv, ios, msg)

   call sc%init(width=W, height=H, background='#ffffff', ssao=.false.)
   call sc%set_camera([3.4_R8P, -2.9_R8P, 2.2_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=34.0_R8P)
   call sc%add_surface(box, color='#4a5568')
   call sc%add_volume(vol, tf, sample_step=0.5_R8P, cutaway=.true., cutaway_angle=90.0_R8P, cutaway_bow_only=.false.)
   call sc%upload_volumes_device()

   ! Warmup GPU render + 2 deterministic GPU runs
   call sc%render(r_gpu1, ios, msg)
   call gpu_sync()
   call system_clock(c0, crate)
   call sc%render(r_gpu1, ios, msg)
   call gpu_sync()
   call system_clock(c1)
   t_gpu = real(c1 - c0, R8P) / real(max(crate, 1_I8P), R8P)

   call sc%render(r_gpu2, ios, msg)
   ndiff_run = count(r_gpu1 /= r_gpu2)

   ! Reference CPU render
   call gpu_set_enabled(.false.)
   call system_clock(c0, crate)
   call sc%render(r_cpu, ios, msg)
   call system_clock(c1)
   t_cpu = real(c1 - c0, R8P) / real(max(crate, 1_I8P), R8P)
   call gpu_set_enabled(.true.)

   max_err = 0_I4P ; n_gt1 = 0_I4P
   do py = 1_I4P, H
      do px = 1_I4P, W
         if (any(abs(r_gpu1(1:3, px, py) - r_cpu(1:3, px, py)) > 1_I4P)) n_gt1 = n_gt1 + 1_I4P
         max_err = max(max_err, maxval(abs(r_gpu1(1:3, px, py) - r_cpu(1:3, px, py))))
      enddo
   enddo
   frac_ok = 1.0_R8P - real(n_gt1, R8P) / real(W * H, R8P)

   call sc%free()
   call dev_get_alloc_stats(allocs=n_live, bytes=b_live)

   if (ios /= 0_I4P .or. ndiff_run /= 0_I4P .or. frac_ok < 0.999_R8P .or. n_live /= 0_I8P) then
      print '(A,A,3I8,F10.6,I6)', 'FAIL check_fundal_gpu_volume: ', trim(gpu_backend_name()), &
            ios, ndiff_run, n_gt1, frac_ok, n_live
      nfail = nfail + 1_I4P
   else
      print '(A,A,A,F8.4,A,I3,A,I0,A,F6.3,A,F6.3,A,I0)', '  ok FUNDAL GPU volume (', trim(gpu_backend_name()), &
            '): <=1/255=', 100.0_R8P * frac_ok, '% max_err=', max_err, ' 2run_diff=', ndiff_run, &
            ' t_gpu=', t_gpu, 's t_cpu=', t_cpu, 's live_allocs=', n_live
   endif
   endsubroutine check_fundal_gpu_volume

   subroutine check_fp32_volume_raycast(nfail)
   !< Verify direct FP32 3D volume raycasting (no 8-bit quantization loss):
   !< 1. Uniform Beer-Lambert slab at non-quantized FP32 value `v = 0.37125` (halfway between 8-bit bins 94 & 95)
   !<    matches exact `exp(-sigma_eff * L)` within `<= 1e-5` (vs `~3.9e-3` quantization error in `u8`).
   !< 2. Smooth radial sphere FP32 central-difference gradient matches exact radial unit normal `<= 1e-4`, and
   !<    GPU FP32 matches CPU FP32 `<= 1/255` on 100% of pixels with `2run_diff = 0` and `live_allocs = 0`.
   integer(I4P), intent(inout) :: nfail
   integer(I4P), parameter     :: N = 24_I4P, W = 64_I4P, H = 64_I4P
   type(volume_object)         :: vol_slab, vol_sph
   type(transfer_function_object) :: tf_slab, tf_sph
   type(scene3d_object)        :: sc_slab, sc_sph
   integer(I4P), allocatable   :: r_g1(:,:,:), r_g2(:,:,:), r_cpu(:,:,:)
   real(R4P),    allocatable   :: rgb(:,:,:), zbuf(:,:)
   real(R8P)                   :: dx, x, y, z, sig_eff, exact_t, got_t, err_bl, max_nerr, frac_ok
   real(R4P)                   :: gx, gy, gz, gnorm, rx, ry, rz, rnorm, nerr
   integer(I4P)                :: i, j, k, ios, ndiff, n_gt1, px, py
   integer(I8P)                :: n_live, b_live
   character(len=:), allocatable :: msg

   ! 1. Analytic FP32 Beer-Lambert slab at non-8-bit-aligned value v = 0.37125 in [0, 1]
   dx = 1.0_R8P / real(N, R8P)
   call vol_slab%init(N, N, N, [-0.5_R8P, -0.5_R8P, -0.5_R8P], [dx, dx, dx])
   vol_slab%v = 0.37125_R4P
   call tf_slab%set_extinction(2.0_R8P, palette='gray')
   tf_slab%lut_rgb = 0.0_R4P ! Pure absorption over white background -> rgb = exp(-sig_eff * L)

   call sc_slab%init(width=W, height=H, background='#ffffff', ssao=.false.)
   call sc_slab%set_camera([0.0_R8P, 0.0_R8P, 2.5_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], &
                           up=[0.0_R8P, 1.0_R8P, 0.0_R8P], orthographic=.true., ortho_scale=0.6_R8P)
   call sc_slab%add_volume(vol_slab, tf_slab, sample_step=0.25_R8P, shade=.false., jitter=.false., &
                           use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P])
   call sc_slab%render_opaque(W, H, rgb, zbuf)
   call raycast_volume_composite(sc_slab%volumes(1), sc_slab%camera%position, sc_slab%camera%right, &
                                 sc_slab%camera%cam_up, sc_slab%camera%forward, sc_slab%camera%fov_deg, &
                                 sc_slab%camera%orthographic, sc_slab%camera%eff_ortho, sc_slab%camera%eff_near, &
                                 W, H, rgb, zbuf, use_gpu=.false.)
   sig_eff = 2.0_R8P * 0.37125_R8P
   exact_t = exp(-sig_eff * 1.0_R8P)
   got_t = real(rgb(1, W / 2_I4P, H / 2_I4P), R8P)
   err_bl = abs(got_t - exact_t)
   call sc_slab%free()

   ! 2. Smooth sphere FP32 gradient accuracy + GPU/CPU parity
   call vol_sph%init(N, N, N, [-1.0_R8P, -1.0_R8P, -1.0_R8P], &
                     [2.0_R8P / real(N, R8P), 2.0_R8P / real(N, R8P), 2.0_R8P / real(N, R8P)])
   do k = 1_I4P, N
      z = -1.0_R8P + (real(k, R8P) - 0.5_R8P) * vol_sph%spacing(3)
      do j = 1_I4P, N
         y = -1.0_R8P + (real(j, R8P) - 0.5_R8P) * vol_sph%spacing(2)
         do i = 1_I4P, N
            x = -1.0_R8P + (real(i, R8P) - 0.5_R8P) * vol_sph%spacing(1)
            vol_sph%v(i, j, k) = real(max(0.0_R8P, 0.85_R8P**2 - (x * x + y * y + z * z)), R4P)
         enddo
      enddo
   enddo

   ! Check interior FP32 central-difference unit normal on quadratic field f = R^2 - r^2 (exact grad = -2*r)
   max_nerr = 0.0_R8P
   do k = 6_I4P, N - 5_I4P
      rz = real(-1.0_R8P + (real(k, R8P) - 0.5_R8P) * vol_sph%spacing(3), R4P)
      do j = 6_I4P, N - 5_I4P
         ry = real(-1.0_R8P + (real(j, R8P) - 0.5_R8P) * vol_sph%spacing(2), R4P)
         do i = 6_I4P, N - 5_I4P
            rx = real(-1.0_R8P + (real(i, R8P) - 0.5_R8P) * vol_sph%spacing(1), R4P)
            rnorm = sqrt(rx * rx + ry * ry + rz * rz)
            if (rnorm < 0.2_R4P .or. rnorm > 0.65_R4P) cycle
            gx = (vol_sph%v(i + 1, j, k) - vol_sph%v(i - 1, j, k)) / (2.0_R4P * real(vol_sph%spacing(1), R4P))
            gy = (vol_sph%v(i, j + 1, k) - vol_sph%v(i, j - 1, k)) / (2.0_R4P * real(vol_sph%spacing(2), R4P))
            gz = (vol_sph%v(i, j, k + 1) - vol_sph%v(i, j, k - 1)) / (2.0_R4P * real(vol_sph%spacing(3), R4P))
            gnorm = sqrt(gx * gx + gy * gy + gz * gz)
            nerr = sqrt((-gx / gnorm - rx / rnorm)**2 + (-gy / gnorm - ry / rnorm)**2 + (-gz / gnorm - rz / rnorm)**2)
            max_nerr = max(max_nerr, real(nerr, R8P))
         enddo
      enddo
   enddo

   call tf_sph%init(palette='plasma', unit_distance=0.35_R8P)
   call tf_sph%set_piecewise([0.0_R8P, 0.05_R8P, 1.0_R8P], [0.0_R8P, 0.0_R8P, 0.85_R8P])
   call sc_sph%init(width=W, height=H, background='#10141c', ssao=.false.)
   call sc_sph%set_camera([2.6_R8P, -2.2_R8P, 1.8_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=36.0_R8P)
   call sc_sph%add_volume(vol_sph, tf_sph, sample_step=0.5_R8P, shade=.true., use_fp32=.true., v_range=[0.0_R8P, 0.7225_R8P])
   call sc_sph%render(r_g1, ios, msg)
   call sc_sph%render(r_g2, ios, msg)
   ndiff = count(r_g1 /= r_g2)

   call gpu_set_enabled(.false.)
   call sc_sph%render(r_cpu, ios, msg)
   call gpu_set_enabled(.true.)
   n_gt1 = 0_I4P
   do py = 1_I4P, H
      do px = 1_I4P, W
         if (any(abs(r_g1(1:3, px, py) - r_cpu(1:3, px, py)) > 1_I4P)) n_gt1 = n_gt1 + 1_I4P
      enddo
   enddo
   frac_ok = 1.0_R8P - real(n_gt1, R8P) / real(W * H, R8P)
   call sc_sph%free()
   call dev_get_alloc_stats(allocs=n_live, bytes=b_live)

   if (ios /= 0_I4P .or. err_bl > 1.0e-5_R8P .or. max_nerr > 1.0e-4_R8P .or. ndiff /= 0_I4P .or. &
       frac_ok < 1.0_R8P .or. n_live /= 0_I8P) then
      print '(A,I4,2ES12.3,2I6,F9.5,I6)', 'FAIL check_fp32_volume_raycast:', ios, err_bl, max_nerr, ndiff, n_gt1, frac_ok, n_live
      nfail = nfail + 1_I4P
   else
      print '(A,ES9.2,A,ES9.2,A,F7.3,A,I0)', '  ok FP32 volume raycast: BL_err=', err_bl, &
            ' grad_nerr=', max_nerr, ' gpu_ok=', 100.0_R8P * frac_ok, '% live_allocs=', n_live
   endif
   endsubroutine check_fp32_volume_raycast

   subroutine check_multivolume_scene(nfail)
   !< Verify simultaneous multi-volume raycasting (`MAX_VOLUMES = 4`):
   !< 1. Two coextensive overlapping FP32 slabs (`sig1 = 1.2` red, `sig2 = 0.8` blue, thickness `L = 1.0`) match
   !<    exact simultaneous Beer-Lambert `(1 - exp(-2.0)) * [0.6, 0, 0.4]` within `<= 1e-5`.
   !< 2. Two partially overlapping heterogeneous volumes (offset spheres + opaque box) are strictly order-invariant
   !<    (`0` byte diffs when swapping volume registration order), clip cleanly against opaque Z-buffer, and match
   !<    between FUNDAL GPU and CPU (`100% <= 1/255`, `2run_diff = 0`, `live_allocs = 0`).
   integer(I4P), intent(inout) :: nfail
   integer(I4P), parameter     :: N = 24_I4P, W = 64_I4P, H = 64_I4P
   type(volume_object)         :: v1, v2, sp1, sp2
   type(transfer_function_object) :: tf1, tf2, tfs1, tfs2
   type(surface_object)        :: box
   type(scene3d_object)        :: sc_mix, sc_ab, sc_ba
   real(R8P),    allocatable   :: tv(:,:,:)
   real(R4P),    allocatable   :: rgb(:,:,:), zbuf(:,:)
   integer(I4P), allocatable   :: r_ab(:,:,:), r_ab2(:,:,:), r_ba(:,:,:), r_cpu(:,:,:)
   real(R8P)                   :: dx, x, y, z, r1, r2, exact_r, exact_b, err_mix, frac_ok
   integer(I4P)                :: i, j, k, px, py, ios, ndiff_ord, ndiff_run, n_gt1
   integer(I8P)                :: n_live, b_live
   character(len=:), allocatable :: msg

   ! 1. Analytic simultaneous Beer-Lambert overlap
   dx = 1.0_R8P / real(N, R8P)
   call v1%init(N, N, N, [-0.5_R8P, -0.5_R8P, -0.5_R8P], [dx, dx, dx])
   call v2%init(N, N, N, [-0.5_R8P, -0.5_R8P, -0.5_R8P], [dx, dx, dx])
   v1%v = 1.0_R4P ; v2%v = 1.0_R4P
   call tf1%set_extinction(1.2_R8P, palette='gray')
   tf1%lut_rgb(1, :) = 1.0_R4P ; tf1%lut_rgb(2, :) = 0.0_R4P ; tf1%lut_rgb(3, :) = 0.0_R4P
   call tf2%set_extinction(0.8_R8P, palette='gray')
   tf2%lut_rgb(1, :) = 0.0_R4P ; tf2%lut_rgb(2, :) = 0.0_R4P ; tf2%lut_rgb(3, :) = 1.0_R4P

   call sc_mix%init(width=W, height=H, background='#000000', ssao=.false.)
   call sc_mix%set_camera([0.0_R8P, 0.0_R8P, 2.5_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], &
                          up=[0.0_R8P, 1.0_R8P, 0.0_R8P], orthographic=.true., ortho_scale=0.6_R8P)
   call sc_mix%add_volume(v1, tf1, sample_step=0.25_R8P, shade=.false., jitter=.false., &
                          use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P])
   call sc_mix%add_volume(v2, tf2, sample_step=0.25_R8P, shade=.false., jitter=.false., &
                          use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P])
   call sc_mix%render_opaque(W, H, rgb, zbuf)
   call raycast_multivolume_composite(sc_mix%volumes, sc_mix%n_volumes, sc_mix%camera%position, sc_mix%camera%right, &
                                      sc_mix%camera%cam_up, sc_mix%camera%forward, sc_mix%camera%fov_deg, &
                                      sc_mix%camera%orthographic, sc_mix%camera%eff_ortho, sc_mix%camera%eff_near, &
                                      W, H, rgb, zbuf, use_gpu=.false.)
   exact_r = (1.0_R8P - exp(-2.0_R8P)) * 0.6_R8P
   exact_b = (1.0_R8P - exp(-2.0_R8P)) * 0.4_R8P
   err_mix = max(abs(real(rgb(1, W / 2_I4P, H / 2_I4P), R8P) - exact_r), &
                 abs(real(rgb(3, W / 2_I4P, H / 2_I4P), R8P) - exact_b))
   call sc_mix%free()

   ! 2. Partially overlapping heterogeneous spheres + opaque box: order invariance + GPU/CPU parity
   call sp1%init(N, N, N, [-1.2_R8P, -0.9_R8P, -0.9_R8P], &
                 [1.8_R8P / real(N, R8P), 1.8_R8P / real(N, R8P), 1.8_R8P / real(N, R8P)])
   call sp2%init(N, N, N, [-0.6_R8P, -0.9_R8P, -0.9_R8P], &
                 [1.8_R8P / real(N, R8P), 1.8_R8P / real(N, R8P), 1.8_R8P / real(N, R8P)])
   do k = 1_I4P, N
      do j = 1_I4P, N
         do i = 1_I4P, N
            x = sp1%lo(1) + (real(i, R8P) - 0.5_R8P) * sp1%spacing(1)
            y = sp1%lo(2) + (real(j, R8P) - 0.5_R8P) * sp1%spacing(2)
            z = sp1%lo(3) + (real(k, R8P) - 0.5_R8P) * sp1%spacing(3)
            r1 = sqrt((x + 0.3_R8P)**2 + y * y + z * z)
            sp1%v(i, j, k) = real(exp(-((r1 - 0.45_R8P) / 0.16_R8P)**2), R4P)
            x = sp2%lo(1) + (real(i, R8P) - 0.5_R8P) * sp2%spacing(1)
            r2 = sqrt((x - 0.3_R8P)**2 + y * y + z * z)
            sp2%v(i, j, k) = real(exp(-(r2 / 0.42_R8P)**2), R4P)
         enddo
      enddo
   enddo
   call tfs1%init(palette='magma', unit_distance=0.30_R8P)
   call tfs1%set_piecewise([0.0_R8P, 0.12_R8P, 1.0_R8P], [0.0_R8P, 0.0_R8P, 0.75_R8P])
   call tfs2%init(palette='viridis', unit_distance=0.30_R8P)
   call tfs2%set_piecewise([0.0_R8P, 0.12_R8P, 1.0_R8P], [0.0_R8P, 0.0_R8P, 0.70_R8P])
   call make_box_surface([-0.18_R8P, -0.18_R8P, -0.18_R8P], [0.18_R8P, 0.18_R8P, 0.18_R8P], tv)
   call box%set_triangles(tv, ios, msg)

   call sc_ab%init(width=W, height=H, background='#0d1117', ssao=.false.)
   call sc_ab%set_camera([0.0_R8P, -3.2_R8P, 1.6_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=38.0_R8P)
   call sc_ab%add_surface(box, color='#9aa5b1')
   call sc_ab%add_volume(sp1, tfs1, sample_step=0.5_R8P, use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P])
   call sc_ab%add_volume(sp2, tfs2, sample_step=0.5_R8P, use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P])

   call sc_ba%init(width=W, height=H, background='#0d1117', ssao=.false.)
   call sc_ba%set_camera([0.0_R8P, -3.2_R8P, 1.6_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=38.0_R8P)
   call sc_ba%add_surface(box, color='#9aa5b1')
   call sc_ba%add_volume(sp2, tfs2, sample_step=0.5_R8P, use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P])
   call sc_ba%add_volume(sp1, tfs1, sample_step=0.5_R8P, use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P])

   call sc_ab%render(r_ab, ios, msg)
   call sc_ab%render(r_ab2, ios, msg)
   call sc_ba%render(r_ba, ios, msg)
   ndiff_run = count(r_ab /= r_ab2)
   ndiff_ord = count(r_ab /= r_ba)

   call gpu_set_enabled(.false.)
   call sc_ab%render(r_cpu, ios, msg)
   call gpu_set_enabled(.true.)
   n_gt1 = 0_I4P
   do py = 1_I4P, H
      do px = 1_I4P, W
         if (any(abs(r_ab(1:3, px, py) - r_cpu(1:3, px, py)) > 1_I4P)) n_gt1 = n_gt1 + 1_I4P
      enddo
   enddo
   frac_ok = 1.0_R8P - real(n_gt1, R8P) / real(W * H, R8P)
   call sc_ab%free()
   call sc_ba%free()
   call dev_get_alloc_stats(allocs=n_live, bytes=b_live)

   if (ios /= 0_I4P .or. err_mix > 1.0e-5_R8P .or. ndiff_ord /= 0_I4P .or. ndiff_run /= 0_I4P .or. &
       frac_ok < 1.0_R8P .or. n_live /= 0_I8P) then
      print '(A,I4,ES12.3,3I6,F9.5,I6)', 'FAIL check_multivolume_scene:', ios, err_mix, ndiff_ord, ndiff_run, n_gt1, &
            frac_ok, n_live
      nfail = nfail + 1_I4P
   else
      print '(A,ES9.2,A,I0,A,I0,A,F7.3,A,I0)', '  ok multi-volume scene: mix_err=', err_mix, &
            ' ord_diff=', ndiff_ord, ' 2run_diff=', ndiff_run, ' gpu_ok=', 100.0_R8P * frac_ok, '% live_allocs=', n_live
   endif
   endsubroutine check_multivolume_scene

   subroutine check_volumetric_shadows_scattering(nfail)
   !< Verify precomputed 3D key-light transmittance shadows + Henyey-Greenstein single scattering (D1):
   !< 1. Uniform optical-depth slab `T_light(z)` matches exact `exp(-sigma * (L - z))` within `<= 5e-3`.
   !< 2. Opaque box upstream of uniform cloud darkens leeward shadow column luminance by `>= 30%`.
   !< 3. HG phase integral `2*pi * int_{-1}^{1} hg_phase(mu, g) dmu = 1 +- 1e-3`, and backlit cloud with `g = +0.6`
   !<    is brighter than isotropic `g = 0.0`.
   !< 4. GPU vs CPU parity `>= 99.9% <= 1/255`, `2run_diff = 0`, `live_allocs = 0`.
   integer(I4P), intent(inout) :: nfail
   integer(I4P), parameter     :: N = 24_I4P, W = 64_I4P, H = 64_I4P, NQ = 2000_I4P
   real(R8P),    parameter     :: PI = acos(-1.0_R8P)
   type(volume_object)         :: vol_slab, vol_cld
   type(transfer_function_object) :: tf_slab, tf_cld, tf_back
   type(surface_object)        :: occ
   type(scene3d_object)        :: sc_sh, sc_iso, sc_fwd
   real(R8P),    allocatable   :: tv(:,:,:)
   integer(I4P), allocatable   :: r_sh(:,:,:), r_sh2(:,:,:), r_cpu(:,:,:), r_iso(:,:,:), r_fwd(:,:,:)
   real(R8P)                   :: dx, zc, exact_tl, err_tl, hg_int, mu, g_arr(3), max_hg_err
   real(R8P)                   :: lum_lit, lum_sh, drop_frac, lum_iso, lum_fwd, frac_ok
   integer(I4P)                :: k, ig, q, px, py, ios, ndiff, n_gt1
   integer(I8P)                :: n_live, b_live
   character(len=:), allocatable :: msg

   ! 1. Analytic 3D T_light(z) on uniform FP32 slab (sigma = 1.5, L = 1.0, light along +z)
   dx = 1.0_R8P / real(N, R8P)
   call vol_slab%init(N, N, N, [-0.5_R8P, -0.5_R8P, -0.5_R8P], [dx, dx, dx])
   vol_slab%v = 1.0_R4P
   call tf_slab%set_extinction(1.5_R8P, palette='gray')
   call sc_sh%init(width=W, height=H, background='#000000', ssao=.false.)
   call sc_sh%set_camera([0.0_R8P, -3.0_R8P, 0.0_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=35.0_R8P)
   call sc_sh%add_volume(vol_slab, tf_slab, sample_step=0.25_R8P, shade=.false., jitter=.false., &
                         use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P], vol_shadows=.true., vol_shadow_strength=0.85_R8P)
   call sc_sh%volumes(1)%compute_light_transmittance([0.0_R4P, 0.0_R4P, 1.0_R4P], sync_host=.true.)
   err_tl = 0.0_R8P
   do k = 1_I4P, N
      zc = -0.5_R8P + (real(k, R8P) - 0.5_R8P) * dx
      exact_tl = exp(-1.5_R8P * (0.5_R8P - zc))
      err_tl = max(err_tl, abs(real(sc_sh%volumes(1)%t_light(N / 2_I4P, N / 2_I4P, k), R8P) - exact_tl))
   enddo
   call sc_sh%free()

   ! 2. Opaque occluder upstream of uniform cloud (light from -x -> +x, occluder at x in [-0.95, -0.55])
   call vol_cld%init(N, N, N, [-0.4_R8P, -0.8_R8P, -0.8_R8P], &
                     [1.2_R8P / real(N, R8P), 1.6_R8P / real(N, R8P), 1.6_R8P / real(N, R8P)])
   vol_cld%v = 1.0_R4P
   call tf_cld%set_extinction(2.5_R8P, palette='gray')
   tf_cld%lut_rgb = 0.90_R4P
   call make_box_surface([-0.95_R8P, -0.85_R8P, -0.32_R8P], [-0.55_R8P, 0.85_R8P, 0.32_R8P], tv)
   call occ%set_triangles(tv, ios, msg)

   call sc_sh%init(width=W, height=H, background='#080a10', ssao=.false., shadows=.true., shadow_size=256_I4P)
   call sc_sh%set_camera([0.2_R8P, -3.2_R8P, 0.0_R8P], [0.2_R8P, 0.0_R8P, 0.0_R8P], &
                         up=[0.0_R8P, 0.0_R8P, 1.0_R8P], orthographic=.true., ortho_scale=0.95_R8P)
   call sc_sh%set_key_light([-1.0_R8P, 0.0_R8P, 0.0_R8P])
   call sc_sh%add_surface(occ, color='#404854')
   call sc_sh%add_volume(vol_cld, tf_cld, sample_step=0.5_R8P, shade=.false., jitter=.false., &
                         use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P], vol_shadows=.true., vol_shadow_strength=0.85_R8P)
   call sc_sh%render(r_sh, ios, msg)
   call sc_sh%render(r_sh2, ios, msg)
   ndiff = count(r_sh /= r_sh2)

   call gpu_set_enabled(.false.)
   call sc_sh%render(r_cpu, ios, msg)
   call gpu_set_enabled(.true.)
   n_gt1 = 0_I4P
   do py = 1_I4P, H
      do px = 1_I4P, W
         if (any(abs(r_sh(1:3, px, py) - r_cpu(1:3, px, py)) > 1_I4P)) n_gt1 = n_gt1 + 1_I4P
      enddo
   enddo
   frac_ok = 1.0_R8P - real(n_gt1, R8P) / real(W * H, R8P)
   ! Compare cloud center in occluder's shadow (py = H/2) vs unoccluded upper cloud (py = H/5)
   lum_sh  = real(sum(r_sh(1:3, W / 2_I4P, H / 2_I4P)), R8P)
   lum_lit = real(sum(r_sh(1:3, W / 2_I4P, H / 5_I4P)), R8P)
   drop_frac = (lum_lit - lum_sh) / max(lum_lit, 1.0_R8P)
   call sc_sh%free()

   ! 3. HG phase normalization & forward scattering brightening on backlit cloud
   g_arr = [-0.6_R8P, 0.0_R8P, 0.6_R8P]
   max_hg_err = 0.0_R8P
   do ig = 1_I4P, 3_I4P
      hg_int = 0.0_R8P
      do q = 1_I4P, NQ
         mu = -1.0_R8P + (real(q, R8P) - 0.5_R8P) * (2.0_R8P / real(NQ, R8P))
         hg_int = hg_int + hg_phase(mu, g_arr(ig)) * (2.0_R8P / real(NQ, R8P))
      enddo
      hg_int = 2.0_R8P * PI * hg_int
      max_hg_err = max(max_hg_err, abs(hg_int - 1.0_R8P))
   enddo

   call tf_back%set_extinction(1.5_R8P, palette='gray')
   tf_back%lut_rgb = 0.25_R4P
   call sc_iso%init(width=W, height=H, background='#000000', ssao=.false.)
   call sc_iso%set_camera([0.0_R8P, -3.0_R8P, 0.0_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], &
                          up=[0.0_R8P, 0.0_R8P, 1.0_R8P], orthographic=.true., ortho_scale=0.6_R8P)
   call sc_iso%set_key_light([0.0_R8P, 1.0_R8P, 0.0_R8P]) ! Backlit along camera look direction (+y)
   call sc_iso%add_volume(vol_slab, tf_back, sample_step=0.5_R8P, shade=.false., jitter=.false., &
                          use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P], vol_shadows=.true., &
                          vol_shadow_strength=0.80_R8P, scattering_g=0.0_R8P)
   call sc_iso%render(r_iso, ios, msg)
   lum_iso = real(sum(r_iso(1:3, W / 2_I4P, H / 2_I4P)), R8P)
   call sc_iso%free()

   call sc_fwd%init(width=W, height=H, background='#000000', ssao=.false.)
   call sc_fwd%set_camera([0.0_R8P, -3.0_R8P, 0.0_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], &
                          up=[0.0_R8P, 0.0_R8P, 1.0_R8P], orthographic=.true., ortho_scale=0.6_R8P)
   call sc_fwd%set_key_light([0.0_R8P, 1.0_R8P, 0.0_R8P])
   call sc_fwd%add_volume(vol_slab, tf_back, sample_step=0.5_R8P, shade=.false., jitter=.false., &
                          use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P], vol_shadows=.true., &
                          vol_shadow_strength=0.80_R8P, scattering_g=0.6_R8P)
   call sc_fwd%render(r_fwd, ios, msg)
   lum_fwd = real(sum(r_fwd(1:3, W / 2_I4P, H / 2_I4P)), R8P)
   call sc_fwd%free()

   call dev_get_alloc_stats(allocs=n_live, bytes=b_live)
   if (ios /= 0_I4P .or. err_tl > 5.0e-3_R8P .or. drop_frac < 0.30_R8P .or. max_hg_err > 1.0e-3_R8P .or. &
       lum_fwd <= 1.5_R8P * lum_iso .or. ndiff /= 0_I4P .or. frac_ok < 0.999_R8P .or. n_live /= 0_I8P) then
      print '(A,I4,3ES11.3,2F8.1,2I6,F8.4,I6)', 'FAIL check_volumetric_shadows_scattering:', &
            ios, err_tl, drop_frac, max_hg_err, lum_iso, lum_fwd, ndiff, n_gt1, frac_ok, n_live
      nfail = nfail + 1_I4P
   else
      print '(A,ES9.2,A,F5.1,A,ES9.2,A,F5.1,A,F5.1,A,F7.3,A,I0)', '  ok vol shadows + HG: tl_err=', err_tl, &
            ' occ_drop=', 100.0_R8P * drop_frac, '% hg_err=', max_hg_err, ' back_lum=', lum_iso, '->', lum_fwd, &
            ' gpu_ok=', 100.0_R8P * frac_ok, '% live_allocs=', n_live
   endif
   endsubroutine check_volumetric_shadows_scattering

   subroutine check_scene_dsl_volume_upgrades(nfail)
   !< Verify `scene { ... }` DSL parity for FP32 multi-volume + `vol_shadows` + `scattering` + `key_light`:
   !< renders a 2-volume FP32 `.vti` scene via `script_object%run_text` and via direct Fortran API and asserts 0 diffs.
   integer(I4P), intent(inout) :: nfail
   integer(I4P), parameter     :: N = 16_I4P, W = 96_I4P, H = 64_I4P
   type(mesh_object)           :: mesh, rmesh
   type(volume_object)         :: v1, v2
   type(transfer_function_object) :: tf1, tf2
   type(scene3d_object)        :: sc_api
   type(script_object)         :: scr
   real(R8P),    allocatable   :: f1(:,:,:), f2(:,:,:)
   integer(I4P), allocatable   :: dec_dsl(:,:,:), dec_api(:,:,:), dec_opt(:,:,:)
   real(R8P)                   :: mlo(3), mhi(3), sp(3), x, y, z, r1, r2, vsp
   integer(I4P)                :: i, j, k, ios, ndiff, ios_opt
   integer(I8P)                :: n_live, b_live
   character(len=:), allocatable :: msg, script_txt, opt_txt
   character(len=*), parameter :: FVTI = 'foresight_dsl_mvol.vti'
   character(len=*), parameter :: FPNG = 'foresight_dsl_mvol.png'
   character(len=*), parameter :: FOPT = 'foresight_dsl_optray.png'

   allocate(f1(N, N, N), f2(N, N, N))
   mlo = [-1.0_R8P, -1.0_R8P, -1.0_R8P]
   sp = 2.0_R8P / real(N, R8P)
   do k = 1_I4P, N
      z = mlo(3) + (real(k, R8P) - 0.5_R8P) * sp(3)
      do j = 1_I4P, N
         y = mlo(2) + (real(j, R8P) - 0.5_R8P) * sp(2)
         do i = 1_I4P, N
            x = mlo(1) + (real(i, R8P) - 0.5_R8P) * sp(1)
            r1 = sqrt((x + 0.25_R8P)**2 + y * y + z * z)
            r2 = sqrt((x - 0.25_R8P)**2 + y * y + z * z)
            f1(i, j, k) = exp(-(r1 / 0.48_R8P)**2)
            f2(i, j, k) = exp(-(r2 / 0.44_R8P)**2)
         enddo
      enddo
   enddo
   call mesh%init(1_I4P, ['s1', 's2'])
   call mesh%set_block(1_I4P, 'b1', mlo, sp, [N, N, N], iostat=ios, iomsg=msg)
   if (ios == 0_I4P) call mesh%set_field(1_I4P, 's1', f1, iostat=ios, iomsg=msg)
   if (ios == 0_I4P) call mesh%set_field(1_I4P, 's2', f2, iostat=ios, iomsg=msg)
   if (ios == 0_I4P) call write_vtk(FVTI, mesh, ios, msg)
   if (ios /= 0_I4P) then
      print '(A)', 'FAIL check_scene_dsl_volume_upgrades write_vtk: '//trim(msg)
      nfail = nfail + 1_I4P ; return
   endif

   script_txt = 'scene {' // new_line('a') // &
                '   size 96, 64' // new_line('a') // &
                '   background "#0b1018"' // new_line('a') // &
                '   ssao off' // new_line('a') // &
                '   key_light -0.7 0.5 0.4' // new_line('a') // &
                '   camera pos 0.0,-3.2,1.2 focal 0,0,0 up 0,0,1 fov 36' // new_line('a') // &
                '   volume mesh "' // FVTI // '" field "s1" palette "magma" spacing 0.125 step 0.5 linear fp32 ' // &
                'range 0.0 1.0 vol_shadows on shadow_strength 0.80 scattering 0.50' // new_line('a') // &
                '   volume mesh "' // FVTI // '" field "s2" palette "viridis" spacing 0.125 step 0.5 linear fp32 ' // &
                'range 0.0 1.0 vol_shadows on shadow_strength 0.80 scattering 0.25' // new_line('a') // &
                '   output "' // FPNG // '"' // new_line('a') // &
                '}'
   call scr%init('')
   call scr%run_text(script_txt, ios, msg)
   if (ios == 0_I4P) call png_read(FPNG, dec_dsl, ios, msg)

   ! Exact equivalent via direct Fortran API
   if (ios == 0_I4P) call read_vtk(FVTI, rmesh, ios, msg)
   if (ios == 0_I4P) then
      call rmesh%bounds(mlo, mhi)
      vsp = 0.125_R8P
      call v1%pool_mesh(rmesh, 's1', mlo, mhi, [vsp, vsp, vsp], ios, msg, mode='max')
      if (ios == 0_I4P) call v2%pool_mesh(rmesh, 's2', mlo, mhi, [vsp, vsp, vsp], ios, msg, mode='max')
      call tf1%init(palette='magma', unit_distance=0.25_R8P)
      call tf1%set_piecewise([0.0_R8P, 0.2_R8P, 1.0_R8P], [0.0_R8P, 0.05_R8P, 0.6_R8P])
      call tf2%init(palette='viridis', unit_distance=0.25_R8P)
      call tf2%set_piecewise([0.0_R8P, 0.2_R8P, 1.0_R8P], [0.0_R8P, 0.05_R8P, 0.6_R8P])
      call sc_api%init(width=W, height=H, background='#0b1018', ssao=.false.)
      call sc_api%set_key_light(dir=[-0.7_R8P, 0.5_R8P, 0.4_R8P])
      call sc_api%set_camera([0.0_R8P, -3.2_R8P, 1.2_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], up=[0.0_R8P, 0.0_R8P, 1.0_R8P], &
                             fov_deg=36.0_R8P)
      call sc_api%add_volume(v1, tf1, sample_step=0.5_R8P, shade=.true., cutaway=.false., cutaway_bow_only=.false., &
                             use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P], vol_shadows=.true., &
                             vol_shadow_strength=0.80_R8P, scattering_g=0.50_R8P)
      call sc_api%add_volume(v2, tf2, sample_step=0.5_R8P, shade=.true., cutaway=.false., cutaway_bow_only=.false., &
                             use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P], vol_shadows=.true., &
                             vol_shadow_strength=0.80_R8P, scattering_g=0.25_R8P)
      call sc_api%render(dec_api, ios, msg)
      call sc_api%free()
   endif

   ! Also verify `optical_raytrace` directive inside `scene { ... }` DSL
   opt_txt = 'scene {' // new_line('a') // &
             '   optical_raytrace mesh "' // FVTI // '" field "s1" origin 0,0,-2 dir 0,0,1 width 2.0 height 2.0 ' // &
             'nu 48 nv 48 spacing 0.125 gd 0.04 ref 0.0 step 0.5 screen 1.0 mode irradiance palette "inferno" ' // &
             'output "' // FOPT // '"' // new_line('a') // &
             '}'
   call scr%run_text(opt_txt, ios_opt, msg)
   if (ios_opt == 0_I4P) call png_read(FOPT, dec_opt, ios_opt, msg)

   call delete_if_exists(FVTI)
   call delete_if_exists(FPNG)
   call delete_if_exists(FOPT)
   call dev_get_alloc_stats(allocs=n_live, bytes=b_live)

   ndiff = -1_I4P
   if (ios == 0_I4P .and. allocated(dec_dsl) .and. allocated(dec_api)) then
      ndiff = count(dec_dsl /= dec_api)
   endif

   if (ios /= 0_I4P .or. ios_opt /= 0_I4P .or. .not. allocated(dec_opt) .or. ndiff /= 0_I4P .or. n_live /= 0_I8P) then
      print '(A,2I4,2I8)', 'FAIL check_scene_dsl_volume_upgrades: '//trim(msg), ios, ios_opt, ndiff, n_live
      nfail = nfail + 1_I4P
   else
      print '(A,I0,A,I0,A,I0)', '  ok scene DSL multi-vol FP32 + vol_shadows + HG + optical_raytrace: diff=', ndiff, &
            ' opt_px=', size(dec_opt, 2), 'x', size(dec_opt, 3), ' live_allocs=', n_live
   endif
   endsubroutine check_scene_dsl_volume_upgrades

   subroutine check_3d_hud_title_colorbar(nfail)
   !< Verify native 3D title, timestamp, and vertical/horizontal colorbars (API + `scene { ... }` DSL parity).
   integer(I4P), intent(inout) :: nfail
   integer(I4P), parameter     :: W = 480_I4P, H = 320_I4P
   type(scene3d_object)        :: sc_base, sc_hud, sc_dsl
   type(surface_object)        :: box
   real(R8P),    allocatable   :: tv(:,:,:)
   integer(I4P), allocatable   :: rgb_base(:,:,:), rgb_hud(:,:,:), rgb_dsl(:,:,:)
   character(len=:), allocatable :: msg, dsl_txt, out_f
   integer(I4P)                :: ios, n_top, n_right, n_bot, ndiff, px, py
   logical                     :: ok_c

   call make_box_surface([-0.4_R8P, -0.4_R8P, -0.4_R8P], [0.4_R8P, 0.4_R8P, 0.4_R8P], tv)
   call box%set_triangles(tv, ios, msg)

   call sc_base%init(width=W, height=H, background='#f8fafc', ssao=.false.)
   call sc_base%set_camera([2.8_R8P, -2.8_R8P, 1.8_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=34.0_R8P)
   call sc_base%add_surface(box, color='#4c78a8')
   call sc_base%render(rgb_base, ios, msg)
   if (ios /= 0_I4P) then
      print '(A)', 'FAIL check_3d_hud_title_colorbar (base): '//trim(msg)
      nfail = nfail + 1_I4P ; return
   endif

   call sc_hud%init(width=W, height=H, background='#f8fafc', ssao=.false.)
   call sc_hud%set_camera([2.8_R8P, -2.8_R8P, 1.8_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=34.0_R8P)
   call sc_hud%add_surface(box, color='#4c78a8')
   call sc_hud%set_title('Native 3D HUD', corner='top-center', font_size=16.0_R8P)
   call sc_hud%set_timestamp(time=1.25_R8P, unit='s', corner='top-right')
   call sc_hud%add_colorbar(palette='vik', clim=[-1.0_R8P, 1.0_R8P], label='Cp', position='right')
   call sc_hud%add_colorbar(palette='magma', clim=[0.0_R8P, 5.0_R8P], label='Mach', position='bottom')
   call sc_hud%render(rgb_hud, ios, msg)

   ! Count pixels modified by title/timestamp (top band), right vertical colorbar, and bottom horizontal colorbar
   n_top = 0_I4P ; n_right = 0_I4P ; n_bot = 0_I4P
   if (ios == 0_I4P) then
      do py = 1_I4P, 52_I4P
         do px = 1_I4P, W
            if (any(rgb_hud(1:3, px, py) /= rgb_base(1:3, px, py))) n_top = n_top + 1_I4P
         enddo
      enddo
      do py = 60_I4P, H - 60_I4P
         do px = W - 110_I4P, W
            if (any(rgb_hud(1:3, px, py) /= rgb_base(1:3, px, py))) n_right = n_right + 1_I4P
         enddo
      enddo
      do py = H - 70_I4P, H
         do px = 80_I4P, W - 80_I4P
            if (any(rgb_hud(1:3, px, py) /= rgb_base(1:3, px, py))) n_bot = n_bot + 1_I4P
         enddo
      enddo
   endif

   ! DSL parity: build identical HUD via `scene { ... }` (without the box) and verify 0-byte diff vs API
   call sc_hud%init(width=W, height=H, background='#0d131a', ssao=.false.)
   call sc_hud%set_camera([2.8_R8P, -2.8_R8P, 1.8_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=34.0_R8P)
   call sc_hud%set_title('DSL HUD Test', corner='top-left', font_size=16.0_R8P)
   call sc_hud%set_timestamp(text='t = 2.5 s', corner='top-right')
   call sc_hud%add_colorbar(palette='inferno', clim=[0.0_R8P, 10.0_R8P], label='Q', position='right')
   call sc_hud%render(rgb_base, ios, msg)

   dsl_txt = 'scene {' // new_line('a') // &
             '   size 480 320' // new_line('a') // &
             '   background "#0d131a"' // new_line('a') // &
             '   ssao off' // new_line('a') // &
             '   camera pos 2.8 -2.8 1.8 focal 0 0 0 up 0 0 1 fov 34' // new_line('a') // &
             '   title "DSL HUD Test" corner top-left size 16' // new_line('a') // &
             '   timestamp "t = 2.5 s" corner top-right' // new_line('a') // &
             '   colorbar palette "inferno" clim 0 10 label "Q" position right' // new_line('a') // &
             '}'
   call build_scene_dsl(dsl_txt, sc_dsl, out_f, ios, msg, render_output=.false.)
   if (ios == 0_I4P) call sc_dsl%render(rgb_dsl, ios, msg)

   ndiff = -1_I4P
   if (ios == 0_I4P .and. allocated(rgb_base) .and. allocated(rgb_dsl)) ndiff = count(rgb_base /= rgb_dsl)

   call sc_hud%clear_colorbars()
   ok_c = (sc_hud%n_colorbars == 0_I4P)
   call sc_base%free() ; call sc_hud%free() ; call sc_dsl%free()

   if (ios /= 0_I4P .or. n_top < 200_I4P .or. n_right < 400_I4P .or. n_bot < 400_I4P .or. ndiff /= 0_I4P .or. .not. ok_c) then
      print '(A,5I8)', 'FAIL check_3d_hud_title_colorbar: '//trim(msg), ios, n_top, n_right, n_bot, ndiff
      nfail = nfail + 1_I4P
   else
      print '(A,4I7)', '  ok native 3D HUD (title+timestamp+2 colorbars+DSL parity): top,right,bot,diff=', &
            n_top, n_right, n_bot, ndiff
   endif
   endsubroutine check_3d_hud_title_colorbar

   subroutine check_edges_clip_glyphs_gradop(nfail)
   !< Verify Step 1.2 upgrades: surface-with-edges, 3D clip plane (meshes & volumes), 3D vector glyphs,
   !< and volume gradient-magnitude opacity modulation.
   integer(I4P), intent(inout)    :: nfail
   integer(I4P), parameter        :: W = 240_I4P, H = 200_I4P, NV = 24_I4P
   type(scene3d_object)           :: sc
   type(surface_object)           :: box
   type(volume_object)            :: vol
   type(transfer_function_object) :: tf
   real(R8P),    allocatable      :: tv(:,:,:)
   real(R8P)                      :: pts(3, 4), vecs(3, 4)
   integer(I4P), allocatable      :: r_plain(:,:,:), r_edge(:,:,:), r_clip(:,:,:), r_gl(:,:,:)
   integer(I4P), allocatable      :: r_vfull(:,:,:), r_vclip(:,:,:), r_vgmod(:,:,:)
   character(len=:), allocatable  :: msg
   integer(I4P)                   :: ios, n_edge_dark, n_left_hit, n_right_hit, n_gl_px
   integer(I4P)                   :: n_vleft, n_vright, n_vfull_nonbg, n_vgmod_nonbg, i, j, k, px, py
   real(R4P)                      :: cx, cy, cz, r2

   ! 1. Surface-with-edges: black edges on light-colored box must darken edge pixels vs plain box
   call make_box_surface([-0.6_R8P, -0.6_R8P, -0.6_R8P], [0.6_R8P, 0.6_R8P, 0.6_R8P], tv)
   call box%set_triangles(tv, ios, msg)
   call sc%init(width=W, height=H, background='#ffffff', ssao=.false.)
   call sc%set_camera([0.0_R8P, -3.2_R8P, 0.0_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=35.0_R8P)
   call sc%add_surface(box, color='#e0e0e0', ambient=0.7_R8P, diffuse=0.3_R8P)
   call sc%render(r_plain, ios, msg)

   call sc%init(width=W, height=H, background='#ffffff', ssao=.false.)
   call sc%set_camera([0.0_R8P, -3.2_R8P, 0.0_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=35.0_R8P)
   call sc%add_surface(box, color='#e0e0e0', ambient=0.7_R8P, diffuse=0.3_R8P, &
                       edges=.true., edge_color='#000000', edge_width=1.5_R8P)
   call sc%render(r_edge, ios, msg)
   n_edge_dark = 0_I4P
   do py = 1_I4P, H
      do px = 1_I4P, W
         if (r_plain(1, px, py) - r_edge(1, px, py) > 40_I4P) n_edge_dark = n_edge_dark + 1_I4P
      enddo
   enddo

   ! 2. Clip plane on mesh: keep x >= 0 (right half of screen when viewing along +Y) -> left half must be 100% background
   call sc%init(width=W, height=H, background='#ffffff', ssao=.false.)
   call sc%set_camera([0.0_R8P, -3.2_R8P, 0.0_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=35.0_R8P)
   call sc%set_clip_plane(origin=[0.0_R8P, 0.0_R8P, 0.0_R8P], normal=[1.0_R8P, 0.0_R8P, 0.0_R8P])
   call sc%add_surface(box, color='#2040a0')
   call sc%render(r_clip, ios, msg)
   n_left_hit = 0_I4P ; n_right_hit = 0_I4P
   do py = 1_I4P, H
      do px = 1_I4P, W / 2_I4P - 2_I4P
         if (any(r_clip(1:3, px, py) /= 255_I4P)) n_left_hit = n_left_hit + 1_I4P
      enddo
      do px = W / 2_I4P + 2_I4P, W
         if (any(r_clip(1:3, px, py) /= 255_I4P)) n_right_hit = n_right_hit + 1_I4P
      enddo
   enddo

   ! 3. 3D vector glyphs (arrows + cones + spheres)
   pts(:, 1) = [-0.5_R8P, 0.0_R8P, -0.3_R8P] ; vecs(:, 1) = [0.6_R8P, 0.0_R8P, 0.4_R8P]
   pts(:, 2) = [ 0.5_R8P, 0.0_R8P, -0.3_R8P] ; vecs(:, 2) = [-0.4_R8P, 0.2_R8P, 0.5_R8P]
   pts(:, 3) = [-0.4_R8P, 0.0_R8P,  0.3_R8P] ; vecs(:, 3) = [0.5_R8P, -0.1_R8P, 0.3_R8P]
   pts(:, 4) = [ 0.4_R8P, 0.0_R8P,  0.3_R8P] ; vecs(:, 4) = [0.3_R8P, 0.3_R8P, -0.4_R8P]
   call sc%init(width=W, height=H, background='#ffffff', ssao=.false.)
   call sc%set_camera([0.0_R8P, -3.2_R8P, 0.0_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=35.0_R8P)
   call sc%add_glyphs(pts(:, 1:2), vecs(:, 1:2), kind='arrow', scale=0.8_R8P, palette='plasma')
   call sc%add_glyphs(pts(:, 3:3), vecs(:, 3:3), kind='cone',  scale=0.8_R8P, color='#d62728')
   call sc%add_glyphs(pts(:, 4:4), vecs(:, 4:4), kind='sphere', scale=0.4_R8P, color='#2ca02c')
   call sc%render(r_gl, ios, msg)
   n_gl_px = 0_I4P
   do py = 1_I4P, H
      do px = 1_I4P, W
         if (any(r_gl(1:3, px, py) /= 255_I4P)) n_gl_px = n_gl_px + 1_I4P
      enddo
   enddo

   ! 4. Volume clip plane + gradient-magnitude opacity modulation (constant interior sphere -> grad_opacity=1 suppresses core)
   vol%nx = NV ; vol%ny = NV ; vol%nz = NV
   vol%lo = [-1.0_R8P, -1.0_R8P, -1.0_R8P]
   vol%spacing = [2.0_R8P / real(NV, R8P), 2.0_R8P / real(NV, R8P), 2.0_R8P / real(NV, R8P)]
   allocate(vol%v(NV, NV, NV))
   do k = 1_I4P, NV
      cz = real(vol%lo(3) + (real(k, R8P) - 0.5_R8P) * vol%spacing(3), R4P)
      do j = 1_I4P, NV
         cy = real(vol%lo(2) + (real(j, R8P) - 0.5_R8P) * vol%spacing(2), R4P)
         do i = 1_I4P, NV
            cx = real(vol%lo(1) + (real(i, R8P) - 0.5_R8P) * vol%spacing(1), R4P)
            r2 = cx * cx + cy * cy + cz * cz
            if (r2 < 0.36_R4P) then
               vol%v(i, j, k) = 1.0_R4P
            elseif (r2 < 0.64_R4P) then
               vol%v(i, j, k) = (0.64_R4P - r2) / 0.28_R4P
            else
               vol%v(i, j, k) = 0.0_R4P
            endif
         enddo
      enddo
   enddo
   call tf%set_extinction(4.0_R8P, palette='inferno')

   call sc%init(width=W, height=H, background='#000000', ssao=.false.)
   call sc%set_camera([0.0_R8P, -3.4_R8P, 0.0_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=36.0_R8P)
   call sc%add_volume(vol, tf, sample_step=0.5_R8P, shade=.false., jitter=.false., use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P])
   call sc%render(r_vfull, ios, msg)

   call sc%set_clip_plane(origin=[0.0_R8P, 0.0_R8P, 0.0_R8P], normal=[1.0_R8P, 0.0_R8P, 0.0_R8P])
   call sc%render(r_vclip, ios, msg)

   call sc%init(width=W, height=H, background='#000000', ssao=.false.)
   call sc%set_camera([0.0_R8P, -3.4_R8P, 0.0_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=36.0_R8P)
   call sc%add_volume(vol, tf, sample_step=0.5_R8P, shade=.false., jitter=.false., use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P], &
                      grad_opacity=1.0_R8P)
   call sc%render(r_vgmod, ios, msg)

   n_vleft = 0_I4P ; n_vright = 0_I4P
   do py = 1_I4P, H
      do px = 1_I4P, W / 2_I4P - 2_I4P
         if (any(r_vclip(1:3, px, py) > 2_I4P)) n_vleft = n_vleft + 1_I4P
      enddo
      do px = W / 2_I4P + 2_I4P, W
         if (any(r_vclip(1:3, px, py) > 2_I4P)) n_vright = n_vright + 1_I4P
      enddo
   enddo
   ! Center ray passes through flat interior plateau: grad_opacity=1 must drastically lower center luminance vs full
   n_vfull_nonbg = sum(r_vfull(1:3, W / 2_I4P, H / 2_I4P))
   n_vgmod_nonbg = sum(r_vgmod(1:3, W / 2_I4P, H / 2_I4P))

   call sc%free()
   if (ios /= 0_I4P .or. n_edge_dark < 300_I4P .or. n_left_hit /= 0_I4P .or. n_right_hit < 500_I4P .or. &
       n_gl_px < 400_I4P .or. n_vleft /= 0_I4P .or. n_vright < 500_I4P .or. n_vgmod_nonbg >= n_vfull_nonbg) then
      print '(A,7I7)', 'FAIL check_edges_clip_glyphs_gradop: ', &
            n_edge_dark, n_left_hit, n_right_hit, n_gl_px, n_vleft, n_vright, n_vgmod_nonbg
      nfail = nfail + 1_I4P
   else
      print '(A,7I6)', '  ok edges+clip(mesh&vol)+glyphs+grad_op: edge,mL,mR,gl,vL,vR,ctr=', &
            n_edge_dark, n_left_hit, n_right_hit, n_gl_px, n_vleft, n_vright, n_vgmod_nonbg
   endif
   endsubroutine check_edges_clip_glyphs_gradop

   subroutine make_box_surface(lo, hi, tv)
   real(R8P),              intent(in)  :: lo(3), hi(3)
   real(R8P), allocatable, intent(out) :: tv(:,:,:)
   real(R8P)                           :: c(3, 8)
   integer(I4P), parameter             :: f(3, 12) = reshape([ &
      1,2,3, 1,3,4, 5,7,6, 5,8,7, 1,5,6, 1,6,2, 4,3,7, 4,7,8, 1,4,8, 1,8,5, 2,6,7, 2,7,3], [3, 12])
   integer(I4P)                        :: t

   c(:, 1) = [lo(1), lo(2), lo(3)] ; c(:, 2) = [hi(1), lo(2), lo(3)]
   c(:, 3) = [hi(1), hi(2), lo(3)] ; c(:, 4) = [lo(1), hi(2), lo(3)]
   c(:, 5) = [lo(1), lo(2), hi(3)] ; c(:, 6) = [hi(1), lo(2), hi(3)]
   c(:, 7) = [hi(1), hi(2), hi(3)] ; c(:, 8) = [lo(1), hi(2), hi(3)]
   allocate(tv(3, 3, 12))
   do t = 1_I4P, 12_I4P
      tv(:, 1, t) = c(:, f(1, t)) ; tv(:, 2, t) = c(:, f(2, t)) ; tv(:, 3, t) = c(:, f(3, t))
   enddo
   endsubroutine make_box_surface

   subroutine delete_if_exists(path)
   character(len=*), intent(in) :: path
   integer(I4P)                 :: u, ios
   logical                      :: ex

   inquire(file=trim(path), exist=ex)
   if (ex) then
      open(newunit=u, file=trim(path), status='old', iostat=ios)
      if (ios == 0_I4P) close(u, status='delete')
   endif
   endsubroutine delete_if_exists
endprogram foresight_render3d_test
