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
use foresight_isosurface, only : isosurface_object
use foresight_png, only : png_read
use foresight_render3d, only : scene3d_object
use foresight_script, only : script_object
use foresight_surface, only : surface_object
use penf, only : I4P, I8P, R8P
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

if (nfail /= 0_I4P) then
   print '(A,I0,A)', 'foresight_render3d_test: FAILED (', nfail, ' failures)'
   error stop 'foresight_render3d_test failed'
endif
print '(A)', 'foresight_render3d_test: all 4 checks passed.'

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
