!< Tests for foresight_render3d_grid: multi-view 3D plate compositor (`scene3d_grid_object`) and `scene_grid` DSL.
program foresight_render3d_grid_test
use, intrinsic :: iso_fortran_env, only : error_unit, output_unit
use foresight, only : I4P, R8P, isosurface_object, mesh_object, mesh_plane, run_scene_grid_dsl, scene3d_grid_object, &
                      scene3d_object, script_object, slice_field, surface_object, write_vtk
implicit none

integer(I4P) :: n_pass, n_fail

n_pass = 0_I4P ; n_fail = 0_I4P

call check_multiview_2x2_png()
call check_scene_grid_dsl_parity()
call check_multiview_webgl_html()

write(output_unit, '(A,I0,A,I0,A)') 'foresight_render3d_grid_test: ', n_pass, ' passed, ', n_fail, ' failed'
if (n_fail /= 0_I4P) error stop 'foresight_render3d_grid_test failed'

contains
   subroutine assert_ok(cond, label)
   logical,          intent(in) :: cond
   character(len=*), intent(in) :: label
   if (cond) then
      n_pass = n_pass + 1_I4P
      write(output_unit, '(A)') '  PASS: '//label
   else
      n_fail = n_fail + 1_I4P
      write(error_unit, '(A)') '  FAIL: '//label
   endif
   endsubroutine assert_ok

   subroutine make_sphere(surf, ctr, rad, nlat, nlon, iostat, iomsg)
   type(surface_object),          intent(out) :: surf
   real(R8P),                     intent(in)  :: ctr(3), rad
   integer(I4P),                  intent(in)  :: nlat, nlon
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   real(R8P), allocatable                     :: tv(:,:,:)
   real(R8P)                                  :: pi, t0, t1, p0, p1, v00(3), v10(3), v01(3), v11(3)
   integer(I4P)                               :: il, ip, nt

   pi = acos(-1.0_R8P)
   allocate(tv(3, 3, 2_I4P * nlat * nlon))
   nt = 0_I4P
   do il = 1_I4P, nlat
      t0 = pi * real(il - 1_I4P, R8P) / real(nlat, R8P)
      t1 = pi * real(il, R8P) / real(nlat, R8P)
      do ip = 1_I4P, nlon
         p0 = 2.0_R8P * pi * real(ip - 1_I4P, R8P) / real(nlon, R8P)
         p1 = 2.0_R8P * pi * real(ip, R8P) / real(nlon, R8P)
         v00 = ctr + rad * [sin(t0) * cos(p0), sin(t0) * sin(p0), cos(t0)]
         v10 = ctr + rad * [sin(t1) * cos(p0), sin(t1) * sin(p0), cos(t1)]
         v01 = ctr + rad * [sin(t0) * cos(p1), sin(t0) * sin(p1), cos(t0)]
         v11 = ctr + rad * [sin(t1) * cos(p1), sin(t1) * sin(p1), cos(t1)]
         nt = nt + 1_I4P ; tv(:, 1, nt) = v00 ; tv(:, 2, nt) = v10 ; tv(:, 3, nt) = v11
         nt = nt + 1_I4P ; tv(:, 1, nt) = v00 ; tv(:, 2, nt) = v11 ; tv(:, 3, nt) = v01
      enddo
   enddo
   call surf%set_triangles(tv(:, :, 1:nt), iostat, iomsg)
   endsubroutine make_sphere

   subroutine check_multiview_2x2_png()
   !< Render a 2x2 multi-view 3D plate (iso/top/side/front) and verify exact dimensions + non-bg pixels in all 4 quadrants.
   integer(I4P), parameter       :: W = 640_I4P, H = 480_I4P
   type(surface_object)          :: body
   type(scene3d_object)          :: sc
   type(scene3d_grid_object)     :: sg
   integer(I4P), allocatable     :: rgba(:,:,:)
   integer(I4P)                  :: ios, sz, qcnt(4), px, py, hw, hh, bg(3)
   character(len=:), allocatable :: msg
   character(len=128)            :: env_png
   logical                       :: ex

   call make_sphere(body, [0.0_R8P, 0.0_R8P, 0.0_R8P], 0.45_R8P, 12_I4P, 16_I4P, ios, msg)
   call sg%init(2_I4P, 2_I4P, width=W, height=H, background='#0f172a', title='2x2 Multi-View 3D Test', gap_px=4_I4P)
   call sg%add_shared_colorbar(palette='plasma', clim=[0.0_R8P, 1.0_R8P], label='u / U_inf', position='right')

   call sc%init(width=300_I4P, height=200_I4P, background='#0f172a', ssao=.true.)
   call sc%add_surface(body, color='#e2e8f0')

   call sc%set_camera([2.2_R8P, -2.0_R8P, 1.5_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=30.0_R8P)
   call sg%set_panel(1_I4P, 1_I4P, sc, label='(a) Isometric')

   call sc%set_camera([0.0_R8P, 0.0_R8P, 2.8_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], up=[0.0_R8P, 1.0_R8P, 0.0_R8P], fov_deg=30.0_R8P)
   call sg%set_panel(1_I4P, 2_I4P, sc, label='(b) Top')

   call sc%set_camera([0.0_R8P, -2.8_R8P, 0.0_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], up=[0.0_R8P, 0.0_R8P, 1.0_R8P], fov_deg=30.0_R8P)
   call sg%set_panel(2_I4P, 1_I4P, sc, label='(c) Side')

   call sc%set_camera([2.8_R8P, 0.0_R8P, 0.0_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], up=[0.0_R8P, 0.0_R8P, 1.0_R8P], fov_deg=30.0_R8P)
   call sg%set_panel(2_I4P, 2_I4P, sc, label='(d) Front')

   call sg%render(rgba, ios, msg)
   call assert_ok(ios == 0_I4P .and. size(rgba, 2) == W .and. size(rgba, 3) == H, &
                  'scene3d_grid render produces exact W x H RGBA framebuffer')

   bg = [15_I4P, 23_I4P, 42_I4P]
   hw = (W - 108_I4P) / 2_I4P ; hh = (H + 46_I4P) / 2_I4P
   qcnt = 0_I4P
   do py = 50_I4P, H - 6_I4P
      do px = 6_I4P, W - 114_I4P
         if (abs(rgba(1, px, py) - bg(1)) + abs(rgba(2, px, py) - bg(2)) + abs(rgba(3, px, py) - bg(3)) > 15_I4P) then
            if (py < hh .and. px < hw) then
               qcnt(1) = qcnt(1) + 1_I4P
            elseif (py < hh) then
               qcnt(2) = qcnt(2) + 1_I4P
            elseif (px < hw) then
               qcnt(3) = qcnt(3) + 1_I4P
            else
               qcnt(4) = qcnt(4) + 1_I4P
            endif
         endif
      enddo
   enddo
   call assert_ok(all(qcnt > 500_I4P), 'scene3d_grid all 4 quadrants contain rendered 3D geometry')

   call get_environment_variable('FORESIGHT_GRID_PNG_OUT', env_png)
   if (len_trim(env_png) == 0) env_png = '/tmp/fs_grid_2x2.png'
   call sg%save(trim(env_png), ios, msg)
   inquire(file=trim(env_png), exist=ex, size=sz)
   call assert_ok(ios == 0_I4P .and. ex .and. sz > 2000_I4P, 'scene3d_grid save produces valid composite PNG')
   write(output_unit, '(A,4(I0,1X),A,I0)') '    grid non-bg pixels per panel: ', qcnt, ' png_bytes=', sz
   call sc%free() ; call sg%free()
   endsubroutine check_multiview_2x2_png

   subroutine check_scene_grid_dsl_parity()
   !< Verify `scene_grid { ... }` DSL via script_object matches Fortran `scene3d_grid_object` byte-for-byte.
   integer(I4P), parameter       :: NX = 10_I4P, NY = 10_I4P, NZ = 10_I4P
   type(mesh_object)             :: mesh
   type(isosurface_object)       :: iso
   type(scene3d_object)          :: sc1, sc2
   type(scene3d_grid_object)     :: sg
   type(script_object)           :: scr
   real(R8P)                     :: q(NX, NY, NZ), x, y, z
   integer(I4P)                  :: i, j, k, ios, sz_api, sz_dsl, u1, u2
   character(len=:), allocatable :: msg, dsl, b1, b2
   logical                       :: ex1, ex2

   do k = 1_I4P, NZ
      z = -1.0_R8P + (real(k, R8P) - 0.5_R8P) * 0.2_R8P
      do j = 1_I4P, NY
         y = -1.0_R8P + (real(j, R8P) - 0.5_R8P) * 0.2_R8P
         do i = 1_I4P, NX
            x = -1.0_R8P + (real(i, R8P) - 0.5_R8P) * 0.2_R8P
            q(i, j, k) = exp(-(x*x + y*y + z*z) / 0.35_R8P)
         enddo
      enddo
   enddo
   call mesh%init(1_I4P, ['Q'])
   call mesh%set_block(1_I4P, 'b0', [-1.0_R8P, -1.0_R8P, -1.0_R8P], [0.2_R8P, 0.2_R8P, 0.2_R8P], [NX, NY, NZ], &
                       iostat=ios, iomsg=msg)
   call mesh%set_field(1_I4P, 'Q', q, ios, msg)
   call write_vtk('/tmp/fs_grid_dsl_mesh.vti', mesh, ios, msg)

   ! Fortran API reference
   call iso%extract_mesh(mesh, 'Q', level=0.45_R8P, iostat=ios, iomsg=msg)
   call sg%init(1_I4P, 2_I4P, width=480_I4P, height=240_I4P, background='#101828', title='DSL Parity', gap_px=4_I4P)
   call sc1%init(width=220_I4P, height=180_I4P, background='#101828', ssao=.true.)
   call sc1%set_camera([2.5_R8P, -2.5_R8P, 1.5_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=30.0_R8P)
   call sc1%add_isosurface(iso, color='#38bdf8')
   call sg%set_panel(1_I4P, 1_I4P, sc1, label='Iso')

   call sc2%init(width=220_I4P, height=180_I4P, background='#101828', ssao=.true.)
   call sc2%set_camera([0.0_R8P, 0.0_R8P, 3.2_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], up=[0.0_R8P, 1.0_R8P, 0.0_R8P], fov_deg=30.0_R8P)
   call sc2%add_isosurface(iso, color='#38bdf8')
   call sg%set_panel(1_I4P, 2_I4P, sc2, label='Top')
   call sg%save('/tmp/fs_grid_api.png', ios, msg)

   ! Identical scene_grid { ... } script through foresight_script
   dsl = 'scene_grid {'//new_line('a')// &
         '  rows 1 cols 2'//new_line('a')// &
         '  size 480 240'//new_line('a')// &
         '  background "#101828"'//new_line('a')// &
         '  title "DSL Parity"'//new_line('a')// &
         '  gap 4'//new_line('a')// &
         '  panel 1 1 label "Iso" {'//new_line('a')// &
         '    background "#101828"'//new_line('a')// &
         '    camera pos 2.5 -2.5 1.5 focal 0 0 0 up 0 0 1 fov 30'//new_line('a')// &
         '    isosurface mesh "/tmp/fs_grid_dsl_mesh.vti" field "Q" level 0.45 color "#38bdf8"'//new_line('a')// &
         '  }'//new_line('a')// &
         '  panel 1 2 label "Top" {'//new_line('a')// &
         '    background "#101828"'//new_line('a')// &
         '    camera pos 0 0 3.2 focal 0 0 0 up 0 1 0 fov 30'//new_line('a')// &
         '    isosurface mesh "/tmp/fs_grid_dsl_mesh.vti" field "Q" level 0.45 color "#38bdf8"'//new_line('a')// &
         '  }'//new_line('a')// &
         '  output "/tmp/fs_grid_dsl.png"'//new_line('a')// &
         '}'
   call scr%init('/tmp/fs_grid_dsl_dummy.html')
   call scr%run_text(dsl, ios, msg)
   if (ios /= 0_I4P) write(error_unit, '(A)') '    scene_grid DSL error: '//msg
   inquire(file='/tmp/fs_grid_api.png', exist=ex1, size=sz_api)
   inquire(file='/tmp/fs_grid_dsl.png', exist=ex2, size=sz_dsl)
   call assert_ok(ios == 0_I4P .and. ex1 .and. ex2 .and. sz_api == sz_dsl .and. sz_api > 1000_I4P, &
                  'scene_grid DSL script produces same PNG byte count as Fortran API')
   if (ios == 0_I4P .and. sz_api == sz_dsl .and. sz_api > 0_I4P) then
      allocate(character(len=sz_api) :: b1, b2)
      open(newunit=u1, file='/tmp/fs_grid_api.png', access='stream', form='unformatted', action='read')
      read(u1) b1 ; close(u1)
      open(newunit=u2, file='/tmp/fs_grid_dsl.png', access='stream', form='unformatted', action='read')
      read(u2) b2 ; close(u2)
      call assert_ok(b1 == b2, 'scene_grid DSL PNG is byte-identical (diff=0) to Fortran scene3d_grid_object')
   endif
   call sc1%free() ; call sc2%free() ; call sg%free()
   endsubroutine check_scene_grid_dsl_parity

   subroutine check_multiview_webgl_html()
   !< Verify single-context synchronized multi-viewport WebGL 3D HTML: zero CDN, byte-identical, all 4 panels.
   type(surface_object)          :: body
   type(scene3d_object)          :: sc
   type(scene3d_grid_object)     :: sg
   integer(I4P)                  :: ios, sz1, sz2, u1, u2
   character(len=:), allocatable :: msg, h1, h2
   logical                       :: ex1, ex2, no_cdn, has_scissor, has_link

   call make_sphere(body, [0.0_R8P, 0.0_R8P, 0.0_R8P], 0.45_R8P, 8_I4P, 12_I4P, ios, msg)
   call sg%init(2_I4P, 2_I4P, width=800_I4P, height=600_I4P, background='#0f172a', title='Sync Grid WebGL', sync_cameras=.true.)
   call sg%add_shared_colorbar(palette='plasma', clim=[0.0_R8P, 1.0_R8P], label='Q', position='right')
   call sc%init(width=400_I4P, height=300_I4P, background='#0f172a')
   call sc%add_surface(body, color='#e2e8f0')

   call sc%set_camera([2.2_R8P, -2.0_R8P, 1.5_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=30.0_R8P)
   call sg%set_panel(1_I4P, 1_I4P, sc, label='(a) Iso')
   call sc%set_camera([0.0_R8P, 0.0_R8P, 2.8_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], up=[0.0_R8P, 1.0_R8P, 0.0_R8P], fov_deg=30.0_R8P)
   call sg%set_panel(1_I4P, 2_I4P, sc, label='(b) Top')
   call sc%set_camera([0.0_R8P, -2.8_R8P, 0.0_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], up=[0.0_R8P, 0.0_R8P, 1.0_R8P], fov_deg=30.0_R8P)
   call sg%set_panel(2_I4P, 1_I4P, sc, label='(c) Side')
   call sc%set_camera([2.8_R8P, 0.0_R8P, 0.0_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], up=[0.0_R8P, 0.0_R8P, 1.0_R8P], fov_deg=30.0_R8P)
   call sg%set_panel(2_I4P, 2_I4P, sc, label='(d) Front')

   call sg%save('/tmp/fs_grid_2x2_a.html', ios, msg)
   call assert_ok(ios == 0_I4P, 'scene3d_grid save(.html) succeeds (run 1)')
   call sg%save('/tmp/fs_grid_2x2_b.html', ios, msg)
   inquire(file='/tmp/fs_grid_2x2_a.html', exist=ex1, size=sz1)
   inquire(file='/tmp/fs_grid_2x2_b.html', exist=ex2, size=sz2)
   call assert_ok(ios == 0_I4P .and. ex1 .and. ex2 .and. sz1 == sz2 .and. sz1 > 8000_I4P, &
                  'scene3d_grid HTML size > 8 KB and identical across repeated runs')
   if (ex1 .and. ex2 .and. sz1 == sz2 .and. sz1 > 0_I4P) then
      allocate(character(len=sz1) :: h1, h2)
      open(newunit=u1, file='/tmp/fs_grid_2x2_a.html', access='stream', form='unformatted', action='read')
      read(u1) h1 ; close(u1)
      open(newunit=u2, file='/tmp/fs_grid_2x2_b.html', access='stream', form='unformatted', action='read')
      read(u2) h2 ; close(u2)
      no_cdn      = (index(h1, 'http://') == 0_I4P .and. index(h1, 'https://') == 0_I4P)
      has_scissor = (index(h1, 'gl.SCISSOR_TEST') > 0_I4P .and. index(h1, 'gl.viewport(') > 0_I4P)
      has_link    = (index(h1, 'Link Cameras') > 0_I4P .and. index(h1, '(d) Front') > 0_I4P)
      call assert_ok(h1 == h2, 'scene3d_grid HTML is byte-identical across repeated runs')
      call assert_ok(no_cdn .and. has_scissor .and. has_link, &
                     'scene3d_grid HTML has 0 external URLs, single-context gl.scissor/viewport, and Link Cameras HUD')
   endif
   call sc%free() ; call sg%free()
   endsubroutine check_multiview_webgl_html
endprogram foresight_render3d_grid_test
