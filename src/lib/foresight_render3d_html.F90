!< foresight_render3d_html, self-contained zero-CDN WebGL interactive 3D HTML viewer for `scene3d_object`.
module foresight_render3d_html
!< foresight_render3d_html, self-contained zero-CDN WebGL interactive 3D HTML viewer for `scene3d_object`.
!<
!< Serializes all 3D triangle meshes (STL bodies, Q-criterion isosurfaces, streamtubes, slices, glyphs, oil-flow
!< ribbons), Blinn-Phong material parameters, camera basis, clip plane, title/timestamp HUD, colorbar legends, and
!< optional volume AABBs into a single standalone HTML5 + WebGL document (`file://` compatible, zero external URLs).
use foresight_palette, only : palette_object, palette_words
use foresight_png, only : base64_encode
use foresight_render3d_annot, only : MAX_COLORBARS3D, colorbar3d_object, title3d_object
use foresight_sys, only : publish_file, temp_file_path
use penf, only : I1P, I4P, I8P, R4P, R8P

implicit none
private
public :: html3d_grid_object
public :: html3d_grid_panel_object
public :: html3d_mesh_object
public :: html3d_scene_object
public :: write_scene3d_grid_html
public :: write_scene3d_html

type :: html3d_mesh_object
   !< Packed mesh payload handed from `scene3d_object` to the HTML3D writer.
   integer(I4P)              :: n_vertices  = 0_I4P
   integer(I4P)              :: n_triangles = 0_I4P
   real(R4P),    allocatable :: vertices(:,:)  !< World positions `(3, nv)`.
   real(R4P),    allocatable :: normals(:,:)   !< Unit world normals `(3, nv)`.
   integer(I1P), allocatable :: colors(:,:)    !< Pre-baked 8-bit RGB `(3, nv)`.
   integer(I4P), allocatable :: triangles(:,:) !< 1-based vertex indices `(3, nt)`.
   real(R4P)                 :: ambient     = 0.28_R4P
   real(R4P)                 :: diffuse     = 0.68_R4P
   real(R4P)                 :: specular    = 0.25_R4P
   real(R4P)                 :: shininess   = 32.0_R4P
   real(R4P)                 :: opacity     = 1.0_R4P
   logical                   :: two_sided   = .true.
   logical                   :: show_edges  = .false.
   real(R4P)                 :: edge_color(3) = [0.08_R4P, 0.08_R4P, 0.10_R4P]
endtype html3d_mesh_object

type :: html3d_scene_object
   !< Complete scene payload for standalone WebGL HTML export.
   integer(I4P)                        :: width  = 1280_I4P
   integer(I4P)                        :: height = 720_I4P
   real(R4P)                           :: background(3) = [1.0_R4P, 1.0_R4P, 1.0_R4P]
   real(R8P)                           :: cam_pos(3)    = [3.0_R8P, -3.0_R8P, 2.0_R8P]
   real(R8P)                           :: cam_focal(3)  = [0.0_R8P,  0.0_R8P, 0.0_R8P]
   real(R8P)                           :: cam_up(3)     = [0.0_R8P,  0.0_R8P, 1.0_R8P]
   real(R8P)                           :: fov_deg       = 30.0_R8P
   logical                             :: orthographic  = .false.
   real(R8P)                           :: ortho_scale   = 1.0_R8P
   logical                             :: custom_light  = .false.
   real(R4P)                           :: custom_light_dir(3) = [0.0_R4P, 0.0_R4P, 1.0_R4P]
   logical                             :: clip_active   = .false.
   real(R8P)                           :: clip_origin(3) = 0.0_R8P
   real(R8P)                           :: clip_normal(3) = [1.0_R8P, 0.0_R8P, 0.0_R8P]
   type(title3d_object)                :: title_hud
   integer(I4P)                        :: n_colorbars   = 0_I4P
   type(colorbar3d_object)             :: colorbars(MAX_COLORBARS3D)
   integer(I4P)                        :: n_meshes      = 0_I4P
   type(html3d_mesh_object), allocatable :: meshes(:)
   integer(I4P)                        :: n_volumes     = 0_I4P
   real(R4P), allocatable              :: vol_lo(:,:)   !< `(3, n_volumes)`
   real(R4P), allocatable              :: vol_hi(:,:)   !< `(3, n_volumes)`
endtype html3d_scene_object

type :: html3d_grid_panel_object
   !< One viewport panel inside a multi-view WebGL 3D HTML page.
   integer(I4P)              :: row   = 1_I4P
   integer(I4P)              :: col   = 1_I4P
   character(len=160)        :: label = ''
   type(html3d_scene_object) :: scene
endtype html3d_grid_panel_object

type :: html3d_grid_object
   !< Multi-view `rows x cols` WebGL 3D HTML grid payload (single WebGL context via `gl.scissor`/`gl.viewport`).
   integer(I4P)                                :: rows         = 1_I4P
   integer(I4P)                                :: cols         = 1_I4P
   integer(I4P)                                :: width        = 1280_I4P
   integer(I4P)                                :: height       = 720_I4P
   real(R4P)                                   :: background(3) = [1.0_R4P, 1.0_R4P, 1.0_R4P]
   real(R4P)                                   :: border_rgb(3) = [0.72_R4P, 0.72_R4P, 0.76_R4P]
   logical                                     :: sync_cameras = .true.
   type(title3d_object)                        :: title_hud
   integer(I4P)                                :: n_colorbars  = 0_I4P
   type(colorbar3d_object)                     :: colorbars(MAX_COLORBARS3D)
   integer(I4P)                                :: n_panels     = 0_I4P
   type(html3d_grid_panel_object), allocatable :: panels(:)
endtype html3d_grid_object

contains
   subroutine write_scene3d_html(scene, file, iostat, iomsg)
   !< Write a self-contained zero-CDN WebGL interactive 3D HTML page for `scene` atomically to `file`.
   type(html3d_scene_object),     intent(in)  :: scene
   character(len=*),              intent(in)  :: file
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   character(len=:), allocatable              :: tmp, doc_title, b64_v, b64_n, b64_c, b64_i
   character(len=512)                         :: msg
   integer(I4P)                               :: unit, ios, m, iv, nv, nt, idx_type
   integer(I1P), allocatable                  :: raw_v(:), raw_n(:), raw_c(:), raw_i(:)
   real(R8P)                                  :: bmin(3), bmax(3)
   logical                                    :: has_bnds, dark_bg
   real(R4P)                                  :: luma

   iostat = 0_I4P
   iomsg = ''

   ! Compute scene AABB across all meshes and volumes
   bmin = huge(1.0_R8P) ; bmax = -huge(1.0_R8P) ; has_bnds = .false.
   do m = 1_I4P, scene%n_meshes
      if (.not. allocated(scene%meshes)) exit
      do iv = 1_I4P, scene%meshes(m)%n_vertices
         bmin(1) = min(bmin(1), real(scene%meshes(m)%vertices(1, iv), R8P))
         bmin(2) = min(bmin(2), real(scene%meshes(m)%vertices(2, iv), R8P))
         bmin(3) = min(bmin(3), real(scene%meshes(m)%vertices(3, iv), R8P))
         bmax(1) = max(bmax(1), real(scene%meshes(m)%vertices(1, iv), R8P))
         bmax(2) = max(bmax(2), real(scene%meshes(m)%vertices(2, iv), R8P))
         bmax(3) = max(bmax(3), real(scene%meshes(m)%vertices(3, iv), R8P))
         has_bnds = .true.
      enddo
   enddo
   do iv = 1_I4P, scene%n_volumes
      if (.not. allocated(scene%vol_lo)) exit
      bmin = min(bmin, real(scene%vol_lo(:, iv), R8P))
      bmax = max(bmax, real(scene%vol_hi(:, iv), R8P))
      has_bnds = .true.
   enddo
   if (.not. has_bnds) then
      bmin = [-1.0_R8P, -1.0_R8P, -1.0_R8P]
      bmax = [ 1.0_R8P,  1.0_R8P,  1.0_R8P]
   endif

   luma = 0.2126_R4P * scene%background(1) + 0.7152_R4P * scene%background(2) + 0.0722_R4P * scene%background(3)
   dark_bg = (luma < 0.45_R4P)
   if (scene%title_hud%active .and. len_trim(scene%title_hud%text) > 0) then
      doc_title = html_escape(trim(scene%title_hud%text))
   else
      doc_title = 'foresight 3D Interactive Scene'
   endif

   tmp = temp_file_path(trim(file))
   msg = ''
   open(newunit=unit, file=tmp, action='write', status='replace', iostat=ios, iomsg=msg)
   if (ios /= 0_I4P) then
      iostat = ios ; iomsg = trim(file)//': '//trim(msg) ; return
   endif

   call write_html_header(unit, doc_title, scene%background, dark_bg)
   call write_html_body_markup(unit, scene)

   ! Emit embedded scene JSON payload (base64 binary buffers, zero external dependencies)
   write(unit, '(A)') '<script id="fs3d-data" type="application/json">'
   write(unit, '(A)') '{'
   write(unit, '(A,I0,A,I0,A)') '  "width":', scene%width, ',"height":', scene%height, ','
   write(unit, '(A,A,A)') '  "bg":', fmt_vec3_r4(scene%background), ','
   write(unit, '(A,A,A)') '  "bmin":', fmt_vec3_r8(bmin), ','
   write(unit, '(A,A,A)') '  "bmax":', fmt_vec3_r8(bmax), ','
   write(unit, '(A,A,A,A,A,A,A,A,A,A,A,A,A)') '  "camera":{"pos":', fmt_vec3_r8(scene%cam_pos), &
      ',"focal":', fmt_vec3_r8(scene%cam_focal), ',"up":', fmt_vec3_r8(scene%cam_up), &
      ',"fov":', fmt_r8(scene%fov_deg), ',"ortho":', fmt_bool(scene%orthographic), &
      ',"orthoScale":', fmt_r8(scene%ortho_scale), '},'
   write(unit, '(A,A,A,A,A)') '  "light":{"custom":', fmt_bool(scene%custom_light), &
      ',"dir":', fmt_vec3_r4(scene%custom_light_dir), '},'
   write(unit, '(A,A,A,A,A,A,A)') '  "clip":{"active":', fmt_bool(scene%clip_active), &
      ',"origin":', fmt_vec3_r8(scene%clip_origin), ',"normal":', fmt_vec3_r8(scene%clip_normal), '},'

   ! Volumes (AABB wireframe preview)
   write(unit, '(A)', advance='no') '  "volumes":['
   do iv = 1_I4P, scene%n_volumes
      if (iv > 1_I4P) write(unit, '(A)', advance='no') ','
      write(unit, '(A,A,A,A,A)', advance='no') '{"lo":', fmt_vec3_r4(scene%vol_lo(:, iv)), &
         ',"hi":', fmt_vec3_r4(scene%vol_hi(:, iv)), '}'
   enddo
   write(unit, '(A)') '],'

   ! Meshes (base64 binary buffers)
   write(unit, '(A)') '  "meshes":['
   do m = 1_I4P, scene%n_meshes
      nv = scene%meshes(m)%n_vertices
      nt = scene%meshes(m)%n_triangles
      call pack_r4_vec3(scene%meshes(m)%vertices, nv, raw_v)
      call pack_r4_vec3(scene%meshes(m)%normals,  nv, raw_n)
      call pack_u8_vec3(scene%meshes(m)%colors,   nv, raw_c)
      if (nv <= 65535_I4P) then
         idx_type = 16_I4P
         call pack_u16_tri(scene%meshes(m)%triangles, nt, raw_i)
      else
         idx_type = 32_I4P
         call pack_u32_tri(scene%meshes(m)%triangles, nt, raw_i)
      endif
      b64_v = base64_encode(raw_v)
      b64_n = base64_encode(raw_n)
      b64_c = base64_encode(raw_c)
      b64_i = base64_encode(raw_i)
      deallocate(raw_v, raw_n, raw_c, raw_i)

      write(unit, '(A,I0,A,I0,A,I0,A)') '    {"nv":', nv, ',"nt":', nt, ',"it":', idx_type, ','
      write(unit, '(A,A,A,A,A,A,A,A,A)') '     "amb":', fmt_r4(scene%meshes(m)%ambient), &
         ',"dif":', fmt_r4(scene%meshes(m)%diffuse), ',"spc":', fmt_r4(scene%meshes(m)%specular), &
         ',"shi":', fmt_r4(scene%meshes(m)%shininess), ','
      write(unit, '(A,A,A,A,A,A,A,A,A)') '     "alpha":', fmt_r4(scene%meshes(m)%opacity), &
         ',"two":', fmt_bool(scene%meshes(m)%two_sided), ',"edges":', fmt_bool(scene%meshes(m)%show_edges), &
         ',"ec":', fmt_vec3_r4(scene%meshes(m)%edge_color), ','
      write(unit, '(A,A,A)') '     "v":"', b64_v, '",'
      write(unit, '(A,A,A)') '     "n":"', b64_n, '",'
      write(unit, '(A,A,A)') '     "c":"', b64_c, '",'
      if (m < scene%n_meshes) then
         write(unit, '(A,A,A)') '     "i":"', b64_i, '"},'
      else
         write(unit, '(A,A,A)') '     "i":"', b64_i, '"}'
      endif
   enddo
   write(unit, '(A)') '  ]'
   write(unit, '(A)') '}'
   write(unit, '(A)') '</script>'

   call write_webgl_script(unit)
   write(unit, '(A)') '</body>'
   write(unit, '(A)') '</html>'

   call publish_file(unit, tmp, trim(file), ios, msg)
   if (ios /= 0_I4P) then
      iostat = ios ; iomsg = trim(msg)
   endif
   endsubroutine write_scene3d_html

   subroutine write_scene3d_grid_html(grid, file, iostat, iomsg)
   !< Write a self-contained single-context zero-CDN synchronized multi-viewport WebGL 3D HTML page to `file`.
   type(html3d_grid_object),      intent(in)  :: grid
   character(len=*),              intent(in)  :: file
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   character(len=:), allocatable              :: tmp, doc_title, b64_v, b64_n, b64_c, b64_i
   character(len=512)                         :: msg
   integer(I4P)                               :: unit, ios, ip, m, iv, nv, nt, idx_type, ic, k, r, g, b
   integer(I1P), allocatable                  :: raw_v(:), raw_n(:), raw_c(:), raw_i(:)
   real(R8P)                                  :: gbmin(3), gbmax(3), pbmin(3), pbmax(3), vmin, vmax, vmid, c3(3)
   logical                                    :: has_gb, has_pb, dark_bg
   real(R4P)                                  :: luma
   character(len=:), allocatable              :: grad, smin, smid, smax, perr
   type(palette_object)                       :: pal

   iostat = 0_I4P ; iomsg = ''
   gbmin = huge(1.0_R8P) ; gbmax = -huge(1.0_R8P) ; has_gb = .false.
   do ip = 1_I4P, grid%n_panels
      if (.not. allocated(grid%panels)) exit
      do m = 1_I4P, grid%panels(ip)%scene%n_meshes
         if (.not. allocated(grid%panels(ip)%scene%meshes)) exit
         do iv = 1_I4P, grid%panels(ip)%scene%meshes(m)%n_vertices
            gbmin(1) = min(gbmin(1), real(grid%panels(ip)%scene%meshes(m)%vertices(1, iv), R8P))
            gbmin(2) = min(gbmin(2), real(grid%panels(ip)%scene%meshes(m)%vertices(2, iv), R8P))
            gbmin(3) = min(gbmin(3), real(grid%panels(ip)%scene%meshes(m)%vertices(3, iv), R8P))
            gbmax(1) = max(gbmax(1), real(grid%panels(ip)%scene%meshes(m)%vertices(1, iv), R8P))
            gbmax(2) = max(gbmax(2), real(grid%panels(ip)%scene%meshes(m)%vertices(2, iv), R8P))
            gbmax(3) = max(gbmax(3), real(grid%panels(ip)%scene%meshes(m)%vertices(3, iv), R8P))
            has_gb = .true.
         enddo
      enddo
   enddo
   if (.not. has_gb) then
      gbmin = [-1.0_R8P, -1.0_R8P, -1.0_R8P] ; gbmax = [1.0_R8P, 1.0_R8P, 1.0_R8P]
   endif

   luma = 0.2126_R4P * grid%background(1) + 0.7152_R4P * grid%background(2) + 0.0722_R4P * grid%background(3)
   dark_bg = (luma < 0.45_R4P)
   if (grid%title_hud%active .and. len_trim(grid%title_hud%text) > 0) then
      doc_title = html_escape(trim(grid%title_hud%text))
   else
      doc_title = 'foresight 3D Multi-View Interactive Plate'
   endif

   tmp = temp_file_path(trim(file))
   msg = ''
   open(newunit=unit, file=tmp, action='write', status='replace', iostat=ios, iomsg=msg)
   if (ios /= 0_I4P) then
      iostat = ios ; iomsg = trim(file)//': '//trim(msg) ; return
   endif

   call write_html_header(unit, doc_title, grid%background, dark_bg)
   ! Extra grid overlay styles (panel borders + per-panel labels)
   write(unit, '(A)') '<style>'
   write(unit, '(A)') '#grid-ov{position:fixed;inset:0;display:grid;pointer-events:none;z-index:5}'
   write(unit, '(A)') '.gcell{position:relative;border:1px solid var(--hud-bd)}'
   write(unit, '(A)') '.gcell.act{box-shadow:inset 0 0 0 2px var(--btn-hi)}'
   write(unit, '(A)') '.plbl{position:absolute;top:10px;left:10px;background:var(--hud-bg);color:var(--hud-fg);'
   write(unit, '(A)') ' border:1px solid var(--hud-bd);border-radius:6px;padding:3px 8px;font-size:12px;font-weight:600}'
   write(unit, '(A)') '</style>'

   write(unit, '(A)') '<canvas id="gl"></canvas>'
   write(unit, '(A,I0,A,I0,A)') '<div id="grid-ov" style="grid-template-rows:repeat(', grid%rows, &
      ',1fr);grid-template-columns:repeat(', grid%cols, ',1fr)"></div>'
   write(unit, '(A)') '<div id="err-box"></div>'

   if (grid%title_hud%active .and. len_trim(grid%title_hud%text) > 0) then
      write(unit, '(A)') '<div id="title-bar" class="hud">'
      write(unit, '(A,A,A)') '  <h1>', html_escape(trim(grid%title_hud%text)), '</h1>'
      write(unit, '(A)') '</div>'
   endif
   if (grid%title_hud%ts_active .and. len_trim(grid%title_hud%timestamp) > 0) then
      write(unit, '(A,A,A)') '<div id="ts-pill" class="hud">', html_escape(trim(grid%title_hud%timestamp)), '</div>'
   endif

   if (grid%n_colorbars > 0_I4P) then
      write(unit, '(A)') '<div id="cbars">'
      do ic = 1_I4P, min(grid%n_colorbars, MAX_COLORBARS3D)
         if (.not. grid%colorbars(ic)%active) cycle
         call palette_words(trim(grid%colorbars(ic)%palette), pal, perr)
         grad = 'linear-gradient(to top'
         do k = 0_I4P, 16_I4P
            c3 = pal%rgb1(real(k, R8P) / 16.0_R8P)
            r = min(255_I4P, max(0_I4P, nint(255.0_R8P * c3(1), I4P)))
            g = min(255_I4P, max(0_I4P, nint(255.0_R8P * c3(2), I4P)))
            b = min(255_I4P, max(0_I4P, nint(255.0_R8P * c3(3), I4P)))
            grad = grad // ',rgb(' // itoa(r) // ',' // itoa(g) // ',' // itoa(b) // ')'
         enddo
         grad = grad // ')'
         vmin = grid%colorbars(ic)%vmin ; vmax = grid%colorbars(ic)%vmax ; vmid = 0.5_R8P * (vmin + vmax)
         smin = fmt_tick(vmin) ; smid = fmt_tick(vmid) ; smax = fmt_tick(vmax)
         write(unit, '(A)') '  <div class="cbar">'
         if (len_trim(grid%colorbars(ic)%label) > 0) then
            write(unit, '(A,A,A)') '    <div class="cbar-lbl">', html_escape(trim(grid%colorbars(ic)%label)), '</div>'
         endif
         write(unit, '(A)') '    <div class="cbar-body">'
         write(unit, '(A,A,A)') '      <div class="cbar-grad" style="background:', grad, '"></div>'
         write(unit, '(A)') '      <div class="cbar-ticks">'
         write(unit, '(A,A,A)') '        <span>', smax, '</span>'
         write(unit, '(A,A,A)') '        <span>', smid, '</span>'
         write(unit, '(A,A,A)') '        <span>', smin, '</span>'
         write(unit, '(A)') '      </div>'
         write(unit, '(A)') '    </div>'
         write(unit, '(A)') '  </div>'
      enddo
      write(unit, '(A)') '</div>'
   endif

   write(unit, '(A)') '<div id="controls" class="hud">'
   write(unit, '(A)') '  <div class="ctrl-hdr"><span>foresight 3D Grid</span>'
   write(unit, '(A)') '    <button id="btn-fold" title="Collapse controls">&ndash;</button></div>'
   write(unit, '(A)') '  <div class="ctrl-body">'
   write(unit, '(A)') '    <div class="sec"><div class="sec-lbl"><span>Multi-View</span>' // &
      '<span>LMB orbit &middot; RMB pan</span></div>'
   write(unit, '(A)') '      <div class="row">'
   write(unit, '(A)') '        <button id="btn-link">Link Cameras (L)</button>'
   write(unit, '(A)') '        <button id="btn-reset">Reset (R)</button>'
   write(unit, '(A)') '      </div></div>'
   write(unit, '(A)') '    <div class="sec"><div class="sec-lbl"><span>Display</span></div>'
   write(unit, '(A)') '      <div class="row">'
   write(unit, '(A)') '        <button id="btn-edges">Edges (E)</button>'
   write(unit, '(A)') '        <button id="btn-proj">Persp</button>'
   write(unit, '(A)') '        <button id="btn-shot">PNG</button>'
   write(unit, '(A)') '      </div></div>'
   write(unit, '(A)') '    <div class="sec"><div class="sec-lbl"><span>Clip plane</span><span id="clip-val">Off</span></div>'
   write(unit, '(A)') '      <div class="row">'
   write(unit, '(A)') '        <button data-c="off" class="on">Off</button>'
   write(unit, '(A)') '        <button data-c="x">X</button><button data-c="y">Y</button><button data-c="z">Z</button>'
   write(unit, '(A)') '        <button id="btn-cflip">Flip</button>'
   write(unit, '(A)') '      </div>'
   write(unit, '(A)') '      <input id="clip-sld" type="range" min="0" max="1000" value="500" disabled></div>'
   write(unit, '(A)') '  </div>'
   write(unit, '(A)') '</div>'

   write(unit, '(A)') '<div id="cam-bar" class="hud">'
   write(unit, '(A)') '  <span id="cam-txt"></span>'
   write(unit, '(A)') '  <button id="btn-copy">Copy camera</button>'
   write(unit, '(A)') '</div>'

   ! Embedded JSON payload for all grid panels
   write(unit, '(A)') '<script id="fs3d-grid-data" type="application/json">'
   write(unit, '(A)') '{'
   write(unit, '(A,I0,A,I0,A,A,A)') '  "rows":', grid%rows, ',"cols":', grid%cols, ',"sync":', fmt_bool(grid%sync_cameras), ','
   write(unit, '(A,A,A)') '  "bg":', fmt_vec3_r4(grid%background), ','
   write(unit, '(A,A,A)') '  "bmin":', fmt_vec3_r8(gbmin), ','
   write(unit, '(A,A,A)') '  "bmax":', fmt_vec3_r8(gbmax), ','
   write(unit, '(A)') '  "panels":['
   do ip = 1_I4P, grid%n_panels
      pbmin = huge(1.0_R8P) ; pbmax = -huge(1.0_R8P) ; has_pb = .false.
      do m = 1_I4P, grid%panels(ip)%scene%n_meshes
         do iv = 1_I4P, grid%panels(ip)%scene%meshes(m)%n_vertices
            pbmin(1) = min(pbmin(1), real(grid%panels(ip)%scene%meshes(m)%vertices(1, iv), R8P))
            pbmin(2) = min(pbmin(2), real(grid%panels(ip)%scene%meshes(m)%vertices(2, iv), R8P))
            pbmin(3) = min(pbmin(3), real(grid%panels(ip)%scene%meshes(m)%vertices(3, iv), R8P))
            pbmax(1) = max(pbmax(1), real(grid%panels(ip)%scene%meshes(m)%vertices(1, iv), R8P))
            pbmax(2) = max(pbmax(2), real(grid%panels(ip)%scene%meshes(m)%vertices(2, iv), R8P))
            pbmax(3) = max(pbmax(3), real(grid%panels(ip)%scene%meshes(m)%vertices(3, iv), R8P))
            has_pb = .true.
         enddo
      enddo
      if (.not. has_pb) then ; pbmin = gbmin ; pbmax = gbmax ; endif
      write(unit, '(A,I0,A,I0,A,A,A)') '    {"r":', grid%panels(ip)%row, ',"c":', grid%panels(ip)%col, &
         ',"label":"', json_escape(trim(grid%panels(ip)%label)), '",'
      write(unit, '(A,A,A,A,A,A,A)') '     "bg":', fmt_vec3_r4(grid%panels(ip)%scene%background), &
         ',"bmin":', fmt_vec3_r8(pbmin), ',"bmax":', fmt_vec3_r8(pbmax), ','
      write(unit, '(A,A,A,A,A,A,A,A,A,A,A)') '     "camera":{"pos":', fmt_vec3_r8(grid%panels(ip)%scene%cam_pos), &
         ',"focal":', fmt_vec3_r8(grid%panels(ip)%scene%cam_focal), ',"up":', fmt_vec3_r8(grid%panels(ip)%scene%cam_up), &
         ',"fov":', fmt_r8(grid%panels(ip)%scene%fov_deg), ',"ortho":', fmt_bool(grid%panels(ip)%scene%orthographic), '},'
      write(unit, '(A,A,A,A,A)') '     "light":{"custom":', fmt_bool(grid%panels(ip)%scene%custom_light), &
         ',"dir":', fmt_vec3_r4(grid%panels(ip)%scene%custom_light_dir), '},'
      write(unit, '(A)') '     "meshes":['
      do m = 1_I4P, grid%panels(ip)%scene%n_meshes
         nv = grid%panels(ip)%scene%meshes(m)%n_vertices
         nt = grid%panels(ip)%scene%meshes(m)%n_triangles
         call pack_r4_vec3(grid%panels(ip)%scene%meshes(m)%vertices, nv, raw_v)
         call pack_r4_vec3(grid%panels(ip)%scene%meshes(m)%normals,  nv, raw_n)
         call pack_u8_vec3(grid%panels(ip)%scene%meshes(m)%colors,   nv, raw_c)
         if (nv <= 65535_I4P) then
            idx_type = 16_I4P
            call pack_u16_tri(grid%panels(ip)%scene%meshes(m)%triangles, nt, raw_i)
         else
            idx_type = 32_I4P
            call pack_u32_tri(grid%panels(ip)%scene%meshes(m)%triangles, nt, raw_i)
         endif
         b64_v = base64_encode(raw_v) ; b64_n = base64_encode(raw_n)
         b64_c = base64_encode(raw_c) ; b64_i = base64_encode(raw_i)
         deallocate(raw_v, raw_n, raw_c, raw_i)
         write(unit, '(A,I0,A,I0,A,I0,A)') '      {"nv":', nv, ',"nt":', nt, ',"it":', idx_type, ','
         write(unit, '(A,A,A,A,A,A,A,A,A)') '       "amb":', fmt_r4(grid%panels(ip)%scene%meshes(m)%ambient), &
            ',"dif":', fmt_r4(grid%panels(ip)%scene%meshes(m)%diffuse), &
            ',"spc":', fmt_r4(grid%panels(ip)%scene%meshes(m)%specular), &
            ',"shi":', fmt_r4(grid%panels(ip)%scene%meshes(m)%shininess), ','
         write(unit, '(A,A,A,A,A,A,A,A,A)') '       "alpha":', fmt_r4(grid%panels(ip)%scene%meshes(m)%opacity), &
            ',"two":', fmt_bool(grid%panels(ip)%scene%meshes(m)%two_sided), &
            ',"edges":', fmt_bool(grid%panels(ip)%scene%meshes(m)%show_edges), &
            ',"ec":', fmt_vec3_r4(grid%panels(ip)%scene%meshes(m)%edge_color), ','
         write(unit, '(A,A,A)') '       "v":"', b64_v, '",'
         write(unit, '(A,A,A)') '       "n":"', b64_n, '",'
         write(unit, '(A,A,A)') '       "c":"', b64_c, '",'
         if (m < grid%panels(ip)%scene%n_meshes) then
            write(unit, '(A,A,A)') '       "i":"', b64_i, '"},'
         else
            write(unit, '(A,A,A)') '       "i":"', b64_i, '"}'
         endif
      enddo
      if (ip < grid%n_panels) then
         write(unit, '(A)') '     ]},'
      else
         write(unit, '(A)') '     ]}'
      endif
   enddo
   write(unit, '(A)') '  ]'
   write(unit, '(A)') '}'
   write(unit, '(A)') '</script>'

   call write_webgl_grid_script(unit)
   write(unit, '(A)') '</body>'
   write(unit, '(A)') '</html>'

   call publish_file(unit, tmp, trim(file), ios, msg)
   if (ios /= 0_I4P) then
      iostat = ios ; iomsg = trim(msg)
   endif
   endsubroutine write_scene3d_grid_html

   !--- HTML / CSS / Markup Builders -----------------------------------------------------------------------------------

   subroutine write_html_header(unit, doc_title, bg, dark_bg)
   integer(I4P),     intent(in) :: unit
   character(len=*), intent(in) :: doc_title
   real(R4P),        intent(in) :: bg(3)
   logical,          intent(in) :: dark_bg
   integer(I4P)                 :: br, bgc, bb

   br = min(255_I4P, max(0_I4P, nint(255.0_R4P * bg(1), I4P)))
   bgc = min(255_I4P, max(0_I4P, nint(255.0_R4P * bg(2), I4P)))
   bb = min(255_I4P, max(0_I4P, nint(255.0_R4P * bg(3), I4P)))

   write(unit, '(A)') '<!DOCTYPE html>'
   write(unit, '(A)') '<html lang="en">'
   write(unit, '(A)') '<head>'
   write(unit, '(A)') '<meta charset="utf-8">'
   write(unit, '(A)') '<meta name="viewport" content="width=device-width,initial-scale=1">'
   write(unit, '(A,A,A)') '<title>', trim(doc_title), '</title>'
   write(unit, '(A)') '<style>'
   write(unit, '(A)') '*{box-sizing:border-box;margin:0;padding:0}'
   write(unit, '(A,I0,A,I0,A,I0,A)') 'html,body{width:100%;height:100%;overflow:hidden;background:rgb(', &
      br, ',', bgc, ',', bb, ');font-family:system-ui,-apple-system,Segoe UI,Roboto,sans-serif;user-select:none}'
   if (dark_bg) then
      write(unit, '(A)') ':root{--hud-bg:rgba(16,20,28,0.82);--hud-fg:#eef2f7;--hud-bd:rgba(255,255,255,0.18);'
      write(unit, '(A)') ' --btn-bg:rgba(255,255,255,0.10);--btn-hi:#38bdf8}'
   else
      write(unit, '(A)') ':root{--hud-bg:rgba(255,255,255,0.86);--hud-fg:#151a22;--hud-bd:rgba(0,0,0,0.16);'
      write(unit, '(A)') ' --btn-bg:rgba(0,0,0,0.07);--btn-hi:#0284c7}'
   endif
   write(unit, '(A)') '#gl{position:fixed;inset:0;width:100%;height:100%;display:block;cursor:grab}'
   write(unit, '(A)') '#gl:active{cursor:grabbing}'
   write(unit, '(A)') '.hud{position:fixed;background:var(--hud-bg);color:var(--hud-fg);border:1px solid var(--hud-bd);'
   write(unit, '(A)') ' border-radius:8px;backdrop-filter:blur(6px);font-size:12px;line-height:1.35;z-index:10}'
   write(unit, '(A)') '#title-bar{top:12px;left:50%;transform:translateX(-50%);padding:6px 14px;text-align:center;'
   write(unit, '(A)') ' max-width:60vw;pointer-events:none}'
   write(unit, '(A)') '#title-bar h1{font-size:15px;font-weight:600;margin:0}'
   write(unit, '(A)') '#title-bar p{font-size:11px;opacity:0.8;margin-top:2px}'
   write(unit, '(A)') '#ts-pill{top:12px;left:12px;padding:5px 10px;font-family:ui-monospace,monospace;pointer-events:none}'
   write(unit, '(A)') '#vol-pill{bottom:46px;left:12px;padding:5px 10px;font-size:11px;opacity:0.9;pointer-events:none}'
   write(unit, '(A)') '#controls{top:12px;right:12px;width:246px;padding:10px;max-height:calc(100vh - 24px);overflow-y:auto}'
   write(unit, '(A)') '.ctrl-hdr{display:flex;justify-content:space-between;align-items:center;font-weight:600;margin-bottom:6px}'
   write(unit, '(A)') '.sec{margin-top:8px;padding-top:7px;border-top:1px solid var(--hud-bd)}'
   write(unit, '(A)') '.sec-lbl{font-size:11px;font-weight:600;opacity:0.8;margin-bottom:5px;display:flex;'
   write(unit, '(A)') ' justify-content:space-between}'
   write(unit, '(A)') '.row{display:flex;flex-wrap:wrap;gap:4px}'
   write(unit, '(A)') 'button{background:var(--btn-bg);color:var(--hud-fg);border:1px solid var(--hud-bd);'
   write(unit, '(A)') ' border-radius:5px;padding:4px 7px;font-size:11px;cursor:pointer;font-family:inherit}'
   write(unit, '(A)') 'button:hover{border-color:var(--btn-hi)}'
   write(unit, '(A)') 'button.on{background:var(--btn-hi);color:#fff;border-color:var(--btn-hi)}'
   write(unit, '(A)') 'input[type=range]{width:100%;accent-color:var(--btn-hi);margin-top:4px}'
   write(unit, '(A)') '#cam-bar{bottom:10px;left:12px;padding:5px 10px;font-family:ui-monospace,monospace;font-size:11px;'
   write(unit, '(A)') ' display:flex;align-items:center;gap:8px;max-width:calc(100vw - 120px)}'
   write(unit, '(A)') '#cam-txt{overflow:hidden;text-overflow:ellipsis;white-space:nowrap;user-select:text}'
   write(unit, '(A)') '#triad{position:fixed;right:12px;bottom:10px;width:84px;height:84px;pointer-events:none;z-index:10}'
   write(unit, '(A)') '#cbars{position:fixed;left:12px;top:50%;transform:translateY(-50%);display:flex;gap:12px;'
   write(unit, '(A)') ' pointer-events:none;z-index:10}'
   write(unit, '(A)') '.cbar{background:var(--hud-bg);color:var(--hud-fg);border:1px solid var(--hud-bd);border-radius:7px;'
   write(unit, '(A)') ' padding:8px;display:flex;flex-direction:column;align-items:center;gap:4px}'
   write(unit, '(A)') '.cbar-lbl{font-size:11px;font-weight:600;max-width:96px;text-align:center}'
   write(unit, '(A)') '.cbar-body{display:flex;align-items:stretch;gap:6px}'
   write(unit, '(A)') '.cbar-grad{width:14px;height:156px;border-radius:3px;border:1px solid var(--hud-bd)}'
   write(unit, '(A)') '.cbar-ticks{display:flex;flex-direction:column;justify-content:space-between;'
   write(unit, '(A)') ' font-family:ui-monospace,monospace;font-size:10px}'
   write(unit, '(A)') '#err-box{position:fixed;inset:0;display:none;align-items:center;justify-content:center;'
   write(unit, '(A)') ' background:rgba(0,0,0,0.75);color:#fff;font-size:14px;padding:24px;z-index:99}'
   write(unit, '(A)') '.collapsed .ctrl-body{display:none}'
   write(unit, '(A)') '</style>'
   write(unit, '(A)') '</head>'
   write(unit, '(A)') '<body>'
   endsubroutine write_html_header

   subroutine write_html_body_markup(unit, scene)
   integer(I4P),              intent(in) :: unit
   type(html3d_scene_object), intent(in) :: scene
   integer(I4P)                          :: ic, k, r, g, b
   real(R8P)                             :: vmin, vmax, vmid, c3(3)
   character(len=:), allocatable         :: grad, smin, smid, smax, perr
   type(palette_object)                  :: pal

   write(unit, '(A)') '<canvas id="gl"></canvas>'
   write(unit, '(A)') '<canvas id="triad" width="84" height="84"></canvas>'
   write(unit, '(A)') '<div id="err-box"></div>'

   if (scene%title_hud%active .and. len_trim(scene%title_hud%text) > 0) then
      write(unit, '(A)') '<div id="title-bar" class="hud">'
      write(unit, '(A,A,A)') '  <h1>', html_escape(trim(scene%title_hud%text)), '</h1>'
      write(unit, '(A)') '</div>'
   endif

   if (scene%title_hud%ts_active .and. len_trim(scene%title_hud%timestamp) > 0) then
      write(unit, '(A,A,A)') '<div id="ts-pill" class="hud">', html_escape(trim(scene%title_hud%timestamp)), '</div>'
   endif

   if (scene%n_volumes > 0_I4P) then
      write(unit, '(A,I0,A)') '<div id="vol-pill" class="hud">Volume AABB preview (', scene%n_volumes, &
         ' volume(s)) &mdash; save .png for full raycasting</div>'
   endif

   if (scene%n_colorbars > 0_I4P) then
      write(unit, '(A)') '<div id="cbars">'
      do ic = 1_I4P, min(scene%n_colorbars, MAX_COLORBARS3D)
         if (.not. scene%colorbars(ic)%active) cycle
         call palette_words(trim(scene%colorbars(ic)%palette), pal, perr)
         grad = 'linear-gradient(to top'
         do k = 0_I4P, 16_I4P
            c3 = pal%rgb1(real(k, R8P) / 16.0_R8P)
            r = min(255_I4P, max(0_I4P, nint(255.0_R8P * c3(1), I4P)))
            g = min(255_I4P, max(0_I4P, nint(255.0_R8P * c3(2), I4P)))
            b = min(255_I4P, max(0_I4P, nint(255.0_R8P * c3(3), I4P)))
            grad = grad // ',rgb(' // itoa(r) // ',' // itoa(g) // ',' // itoa(b) // ')'
         enddo
         grad = grad // ')'
         vmin = scene%colorbars(ic)%vmin
         vmax = scene%colorbars(ic)%vmax
         vmid = 0.5_R8P * (vmin + vmax)
         smin = fmt_tick(vmin) ; smid = fmt_tick(vmid) ; smax = fmt_tick(vmax)
         write(unit, '(A)') '  <div class="cbar">'
         if (len_trim(scene%colorbars(ic)%label) > 0) then
            write(unit, '(A,A,A)') '    <div class="cbar-lbl">', html_escape(trim(scene%colorbars(ic)%label)), '</div>'
         endif
         write(unit, '(A)') '    <div class="cbar-body">'
         write(unit, '(A,A,A)') '      <div class="cbar-grad" style="background:', grad, '"></div>'
         write(unit, '(A)') '      <div class="cbar-ticks">'
         write(unit, '(A,A,A)') '        <span>', smax, '</span>'
         write(unit, '(A,A,A)') '        <span>', smid, '</span>'
         write(unit, '(A,A,A)') '        <span>', smin, '</span>'
         write(unit, '(A)') '      </div>'
         write(unit, '(A)') '    </div>'
         write(unit, '(A)') '  </div>'
      enddo
      write(unit, '(A)') '</div>'
   endif

   write(unit, '(A)') '<div id="controls" class="hud">'
   write(unit, '(A)') '  <div class="ctrl-hdr"><span>foresight 3D</span>'
   write(unit, '(A)') '    <button id="btn-fold" title="Collapse controls">&ndash;</button></div>'
   write(unit, '(A)') '  <div class="ctrl-body">'
   write(unit, '(A)') '    <div class="sec"><div class="sec-lbl"><span>Views</span><span>LMB orbit &middot; RMB pan</span></div>'
   write(unit, '(A)') '      <div class="row">'
   write(unit, '(A)') '        <button data-v="px">+X</button><button data-v="nx">-X</button>'
   write(unit, '(A)') '        <button data-v="py">+Y</button><button data-v="ny">-Y</button>'
   write(unit, '(A)') '        <button data-v="pz">+Z</button><button data-v="nz">-Z</button>'
   write(unit, '(A)') '        <button data-v="iso">Iso</button><button data-v="reset">Reset</button>'
   write(unit, '(A)') '      </div></div>'
   write(unit, '(A)') '    <div class="sec"><div class="sec-lbl"><span>Display</span></div>'
   write(unit, '(A)') '      <div class="row">'
   write(unit, '(A)') '        <button id="btn-edges">Edges (E)</button>'
   write(unit, '(A)') '        <button id="btn-proj">Persp</button>'
   write(unit, '(A)') '        <button id="btn-shot">PNG</button>'
   write(unit, '(A)') '      </div></div>'
   write(unit, '(A)') '    <div class="sec"><div class="sec-lbl"><span>Clip plane</span><span id="clip-val">Off</span></div>'
   write(unit, '(A)') '      <div class="row">'
   write(unit, '(A)') '        <button data-c="off" class="on">Off</button>'
   write(unit, '(A)') '        <button data-c="x">X</button><button data-c="y">Y</button><button data-c="z">Z</button>'
   write(unit, '(A)') '        <button id="btn-cflip">Flip</button>'
   write(unit, '(A)') '      </div>'
   write(unit, '(A)') '      <input id="clip-sld" type="range" min="0" max="1000" value="500" disabled></div>'
   write(unit, '(A)') '  </div>'
   write(unit, '(A)') '</div>'

   write(unit, '(A)') '<div id="cam-bar" class="hud">'
   write(unit, '(A)') '  <span id="cam-txt"></span>'
   write(unit, '(A)') '  <button id="btn-copy">Copy camera</button>'
   write(unit, '(A)') '</div>'
   endsubroutine write_html_body_markup

   subroutine write_webgl_script(unit)
   !< Emit self-contained zero-CDN WebGL viewer JavaScript (ES6, WebGL1/WebGL2 compatible).
   integer(I4P), intent(in) :: unit

   write(unit, '(A)') '<script>'
   write(unit, '(A)') '(function(){'
   write(unit, '(A)') '"use strict";'
   write(unit, '(A)') 'const S=JSON.parse(document.getElementById("fs3d-data").textContent);'
   write(unit, '(A)') 'const cvs=document.getElementById("gl");'
   write(unit, '(A)') 'const triCvs=document.getElementById("triad");'
   write(unit, '(A)') 'const triCtx=triCvs.getContext("2d");'
   write(unit, '(A)') 'const gl=cvs.getContext("webgl2",{antialias:true,preserveDrawingBuffer:true})||'
   write(unit, '(A)') '  cvs.getContext("webgl",{antialias:true,preserveDrawingBuffer:true});'
   write(unit, '(A)') 'if(!gl){const e=document.getElementById("err-box");e.style.display="flex";'
   write(unit, '(A)') '  e.textContent="WebGL is unavailable in this browser.";return;}'
   write(unit, '(A)') 'const isGL2=(typeof WebGL2RenderingContext!=="undefined"&&gl instanceof WebGL2RenderingContext);'
   write(unit, '(A)') 'const u32Ext=isGL2?true:gl.getExtension("OES_element_index_uint");'
   write(unit, '(A)') 'function b64Bytes(s){const bin=atob(s);const a=new Uint8Array(bin.length);'
   write(unit, '(A)') '  for(let i=0;i<bin.length;i++)a[i]=bin.charCodeAt(i);return a;}'
   write(unit, '(A)') 'function mkSh(type,src){const sh=gl.createShader(type);gl.shaderSource(sh,src);gl.compileShader(sh);'
   write(unit, '(A)') '  if(!gl.getShaderParameter(sh,gl.COMPILE_STATUS))throw new Error(gl.getShaderInfoLog(sh));return sh;}'
   write(unit, '(A)') 'function mkPr(vs,fs){const p=gl.createProgram();gl.attachShader(p,mkSh(gl.VERTEX_SHADER,vs));'
   write(unit, '(A)') '  gl.attachShader(p,mkSh(gl.FRAGMENT_SHADER,fs));gl.linkProgram(p);'
   write(unit, '(A)') '  if(!gl.getProgramParameter(p,gl.LINK_STATUS))throw new Error(gl.getProgramInfoLog(p));return p;}'
   write(unit, '(A)') 'const VS_M=`attribute vec3 aPos;attribute vec3 aNorm;attribute vec3 aCol;'
   write(unit, '(A)') 'uniform mat4 uProj,uView;varying vec3 vWP,vVN,vCol;'
   write(unit, '(A)') 'void main(){vWP=aPos;vec4 vp=uView*vec4(aPos,1.0);'
   write(unit, '(A)') 'vVN=normalize((uView*vec4(aNorm,0.0)).xyz);vCol=aCol;gl_Position=uProj*vp;}`;'
   write(unit, '(A)') 'const FS_M=`precision highp float;varying vec3 vWP,vVN,vCol;'
   write(unit, '(A)') 'uniform vec3 uKey,uFill,uRim,uClipO,uClipN;uniform vec4 uMat;uniform float uAlpha,uTwo,uClipOn;'
   write(unit, '(A)') 'void main(){if(uClipOn>0.5&&dot(vWP-uClipO,uClipN)<0.0)discard;'
   write(unit, '(A)') 'vec3 N=normalize(vVN);vec3 V=vec3(0.0,0.0,1.0);if(uTwo>0.5&&dot(N,V)<0.0)N=-N;'
   write(unit, '(A)') 'float d1=max(0.0,dot(N,uKey));float d2=max(0.0,dot(N,uFill));float rm=max(0.0,dot(N,uRim));'
   write(unit, '(A)') 'vec3 H=normalize(uKey+V);float nh=max(0.0,dot(N,H));'
   write(unit, '(A)') 'float sp=(d1>0.0&&nh>0.001)?uMat.z*pow(nh,uMat.w):0.0;'
   write(unit, '(A)') 'float lit=uMat.x+uMat.y*(0.78*d1+0.22*d2)+0.08*rm;'
   write(unit, '(A)') 'vec3 c=clamp(vCol*lit+vec3(sp),0.0,1.0);gl_FragColor=vec4(c,uAlpha);}`;'
   write(unit, '(A)') 'const VS_L=`attribute vec3 aPos;uniform mat4 uProj,uView;varying vec3 vWP;'
   write(unit, '(A)') 'void main(){vWP=aPos;gl_Position=uProj*uView*vec4(aPos,1.0);}`;'
   write(unit, '(A)') 'const FS_L=`precision highp float;varying vec3 vWP;uniform vec4 uCol;'
   write(unit, '(A)') 'uniform vec3 uClipO,uClipN;uniform float uClipOn;'
   write(unit, '(A)') 'void main(){if(uClipOn>0.5&&dot(vWP-uClipO,uClipN)<0.0)discard;gl_FragColor=uCol;}`;'
   write(unit, '(A)') 'const prM=mkPr(VS_M,FS_M),prL=mkPr(VS_L,FS_L);'
   write(unit, '(A)') 'const locM={aPos:gl.getAttribLocation(prM,"aPos"),aNorm:gl.getAttribLocation(prM,"aNorm"),'
   write(unit, '(A)') '  aCol:gl.getAttribLocation(prM,"aCol"),uProj:gl.getUniformLocation(prM,"uProj"),'
   write(unit, '(A)') '  uView:gl.getUniformLocation(prM,"uView"),uKey:gl.getUniformLocation(prM,"uKey"),'
   write(unit, '(A)') '  uFill:gl.getUniformLocation(prM,"uFill"),uRim:gl.getUniformLocation(prM,"uRim"),'
   write(unit, '(A)') '  uMat:gl.getUniformLocation(prM,"uMat"),uAlpha:gl.getUniformLocation(prM,"uAlpha"),'
   write(unit, '(A)') '  uTwo:gl.getUniformLocation(prM,"uTwo"),uClipOn:gl.getUniformLocation(prM,"uClipOn"),'
   write(unit, '(A)') '  uClipO:gl.getUniformLocation(prM,"uClipO"),uClipN:gl.getUniformLocation(prM,"uClipN")};'
   write(unit, '(A)') 'const locL={aPos:gl.getAttribLocation(prL,"aPos"),uProj:gl.getUniformLocation(prL,"uProj"),'
   write(unit, '(A)') '  uView:gl.getUniformLocation(prL,"uView"),uCol:gl.getUniformLocation(prL,"uCol"),'
   write(unit, '(A)') '  uClipOn:gl.getUniformLocation(prL,"uClipOn"),uClipO:gl.getUniformLocation(prL,"uClipO"),'
   write(unit, '(A)') '  uClipN:gl.getUniformLocation(prL,"uClipN")};'
   write(unit, '(A)') 'const meshes=S.meshes.map(m=>{'
   write(unit, '(A)') '  const vb=gl.createBuffer();gl.bindBuffer(gl.ARRAY_BUFFER,vb);'
   write(unit, '(A)') '  gl.bufferData(gl.ARRAY_BUFFER,new Float32Array(b64Bytes(m.v).buffer),gl.STATIC_DRAW);'
   write(unit, '(A)') '  const nb=gl.createBuffer();gl.bindBuffer(gl.ARRAY_BUFFER,nb);'
   write(unit, '(A)') '  gl.bufferData(gl.ARRAY_BUFFER,new Float32Array(b64Bytes(m.n).buffer),gl.STATIC_DRAW);'
   write(unit, '(A)') '  const cb=gl.createBuffer();gl.bindBuffer(gl.ARRAY_BUFFER,cb);'
   write(unit, '(A)') '  gl.bufferData(gl.ARRAY_BUFFER,b64Bytes(m.c),gl.STATIC_DRAW);'
   write(unit, '(A)') '  const ibBytes=b64Bytes(m.i);'
   write(unit, '(A)') '  const idxArr=(m.it===16)?new Uint16Array(ibBytes.buffer):new Uint32Array(ibBytes.buffer);'
   write(unit, '(A)') '  const ib=gl.createBuffer();gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER,ib);'
   write(unit, '(A)') '  gl.bufferData(gl.ELEMENT_ARRAY_BUFFER,idxArr,gl.STATIC_DRAW);'
   write(unit, '(A)') '  const eArr=(m.it===16)?new Uint16Array(m.nt*6):new Uint32Array(m.nt*6);'
   write(unit, '(A)') '  for(let t=0;t<m.nt;t++){const a=idxArr[3*t],b=idxArr[3*t+1],c=idxArr[3*t+2];'
   write(unit, '(A)') '    eArr[6*t]=a;eArr[6*t+1]=b;eArr[6*t+2]=b;eArr[6*t+3]=c;eArr[6*t+4]=c;eArr[6*t+5]=a;}'
   write(unit, '(A)') '  const eb=gl.createBuffer();gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER,eb);'
   write(unit, '(A)') '  gl.bufferData(gl.ELEMENT_ARRAY_BUFFER,eArr,gl.STATIC_DRAW);'
   write(unit, '(A)') '  return {m,vb,nb,cb,ib,eb,glT:(m.it===16)?gl.UNSIGNED_SHORT:gl.UNSIGNED_INT,'
   write(unit, '(A)') '    count:m.nt*3,ecount:m.nt*6};});'
   write(unit, '(A)') 'const volLines=(function(){if(!S.volumes.length)return null;const pts=[];'
   write(unit, '(A)') '  const E=[[0,1],[2,3],[4,5],[6,7],[0,2],[1,3],[4,6],[5,7],[0,4],[1,5],[2,6],[3,7]];'
   write(unit, '(A)') '  for(const v of S.volumes){const l=v.lo,h=v.hi;'
   write(unit, '(A)') '    const C=[[l[0],l[1],l[2]],[h[0],l[1],l[2]],[l[0],h[1],l[2]],[h[0],h[1],l[2]],'
   write(unit, '(A)') '             [l[0],l[1],h[2]],[h[0],l[1],h[2]],[l[0],h[1],h[2]],[h[0],h[1],h[2]]];'
   write(unit, '(A)') '    for(const e of E){pts.push(...C[e[0]],...C[e[1]]);}}'
   write(unit, '(A)') '  const b=gl.createBuffer();gl.bindBuffer(gl.ARRAY_BUFFER,b);'
   write(unit, '(A)') '  gl.bufferData(gl.ARRAY_BUFFER,new Float32Array(pts),gl.STATIC_DRAW);'
   write(unit, '(A)') '  return {b,count:pts.length/3};})();'
   write(unit, '(A)') 'function sub(a,b){return [a[0]-b[0],a[1]-b[1],a[2]-b[2]];}'
   write(unit, '(A)') 'function add(a,b){return [a[0]+b[0],a[1]+b[1],a[2]+b[2]];}'
   write(unit, '(A)') 'function scl(a,s){return [a[0]*s,a[1]*s,a[2]*s];}'
   write(unit, '(A)') 'function dot(a,b){return a[0]*b[0]+a[1]*b[1]+a[2]*b[2];}'
   write(unit, '(A)') 'function crs(a,b){return [a[1]*b[2]-a[2]*b[1],a[2]*b[0]-a[0]*b[2],a[0]*b[1]-a[1]*b[0]];}'
   write(unit, '(A)') 'function nrm(a){const l=Math.hypot(a[0],a[1],a[2])||1;return [a[0]/l,a[1]/l,a[2]/l];}'
   write(unit, '(A)') 'const bMin=S.bmin,bMax=S.bmax;'
   write(unit, '(A)') 'const bCtr=[0.5*(bMin[0]+bMax[0]),0.5*(bMin[1]+bMax[1]),0.5*(bMin[2]+bMax[2])];'
   write(unit, '(A)') 'const bDiag=Math.hypot(bMax[0]-bMin[0],bMax[1]-bMin[1],bMax[2]-bMin[2])||1;'
   write(unit, '(A)') 'let cam={pos:[...S.camera.pos],focal:[...S.camera.focal],up:[...S.camera.up],'
   write(unit, '(A)') '  fov:S.camera.fov,ortho:S.camera.ortho};'
   write(unit, '(A)') 'let showEdges=meshes.some(x=>x.m.edges);'
   write(unit, '(A)') 'let clip={active:S.clip.active,axis:"x",sign:1,origin:[...S.clip.origin],normal:[...S.clip.normal]};'
   write(unit, '(A)') 'if(clip.active){const ax=Math.abs(clip.normal[0]),ay=Math.abs(clip.normal[1]),az=Math.abs(clip.normal[2]);'
   write(unit, '(A)') '  clip.axis=(ax>=ay&&ax>=az)?"x":(ay>=az?"y":"z");'
   write(unit, '(A)') '  const idx=clip.axis==="x"?0:(clip.axis==="y"?1:2);clip.sign=clip.normal[idx]>=0?1:-1;}'
   write(unit, '(A)') 'function camBasis(){const f=nrm(sub(cam.focal,cam.pos));let r=crs(f,cam.up);'
   write(unit, '(A)') '  if(Math.hypot(...r)<1e-6)r=crs(f,Math.abs(f[2])<0.9?[0,0,1]:[0,1,0]);'
   write(unit, '(A)') '  r=nrm(r);const u=nrm(crs(r,f));return {r,u,f};}'
   write(unit, '(A)') 'function viewMat(b){const p=cam.pos,r=b.r,u=b.u,f=b.f;'
   write(unit, '(A)') '  return new Float32Array([r[0],u[0],-f[0],0, r[1],u[1],-f[1],0, r[2],u[2],-f[2],0,'
   write(unit, '(A)') '    -dot(r,p),-dot(u,p),dot(f,p),1]);}'
   write(unit, '(A)') 'function projMat(w,h){const asp=w/Math.max(h,1);'
   write(unit, '(A)') '  const dist=Math.hypot(...sub(cam.focal,cam.pos))||bDiag;'
   write(unit, '(A)') '  const zn=Math.max(1e-4,Math.min(dist*0.002,bDiag*0.002));'
   write(unit, '(A)') '  const zf=Math.max(dist+bDiag*4,bDiag*20);'
   write(unit, '(A)') '  if(cam.ortho){const sh=dist*Math.tan(cam.fov*Math.PI/360),sw=sh*asp;'
   write(unit, '(A)') '    return new Float32Array([1/sw,0,0,0, 0,1/sh,0,0, 0,0,-2/(zf-zn),0, 0,0,-(zf+zn)/(zf-zn),1]);}'
   write(unit, '(A)') '  const fy=1/Math.tan(cam.fov*Math.PI/360);'
   write(unit, '(A)') '  return new Float32Array([fy/asp,0,0,0, 0,fy,0,0, 0,0,(zf+zn)/(zn-zf),-1, 0,0,2*zf*zn/(zn-zf),0]);}'
   write(unit, '(A)') 'function drawTriad(b){const ctx=triCtx,cx=42,cy=42,L=28;ctx.clearRect(0,0,84,84);'
   write(unit, '(A)') '  const A=[[1,0,0,"X","#ef4444"],[0,1,0,"Y","#22c55e"],[0,0,1,"Z","#3b82f6"]];'
   write(unit, '(A)') '  const P=A.map(a=>({x:dot(a,b.r),y:dot(a,b.u),z:dot(a,b.f),t:a[3],c:a[4]})).sort((p,q)=>q.z-p.z);'
   write(unit, '(A)') '  ctx.lineWidth=2;ctx.font="bold 11px system-ui";ctx.textAlign="center";ctx.textBaseline="middle";'
   write(unit, '(A)') '  for(const p of P){const ex=cx+p.x*L,ey=cy-p.y*L;ctx.strokeStyle=p.c;ctx.fillStyle=p.c;'
   write(unit, '(A)') '    ctx.beginPath();ctx.moveTo(cx,cy);ctx.lineTo(ex,ey);ctx.stroke();'
   write(unit, '(A)') '    ctx.fillText(p.t,cx+p.x*(L+9),cy-p.y*(L+9));}}'
   write(unit, '(A)') 'function fmt3(v){return v.map(x=>Number(x.toPrecision(5))).join(" ");}'
   write(unit, '(A)') 'function camStr(){return "camera pos "+fmt3(cam.pos)+" focal "+fmt3(cam.focal)+'
   write(unit, '(A)') '  " up "+fmt3(cam.up)+" fov "+Number(cam.fov.toPrecision(4))+(cam.ortho?" ortho":"");}'
   write(unit, '(A)') 'function resize(){const dpr=Math.min(window.devicePixelRatio||1,2);'
   write(unit, '(A)') '  const w=Math.max(1,Math.floor(cvs.clientWidth*dpr)),h=Math.max(1,Math.floor(cvs.clientHeight*dpr));'
   write(unit, '(A)') '  if(cvs.width!==w||cvs.height!==h){cvs.width=w;cvs.height=h;gl.viewport(0,0,w,h);}}'
   write(unit, '(A)') 'function render(){resize();const b=camBasis(),V=viewMat(b),P=projMat(cvs.width,cvs.height);'
   write(unit, '(A)') '  gl.clearColor(S.bg[0],S.bg[1],S.bg[2],1);gl.clear(gl.COLOR_BUFFER_BIT|gl.DEPTH_BUFFER_BIT);'
   write(unit, '(A)') '  gl.enable(gl.DEPTH_TEST);gl.depthFunc(gl.LESS);'
   write(unit, '(A)') '  const lKey=S.light.custom?nrm([dot(S.light.dir,b.r),dot(S.light.dir,b.u),-dot(S.light.dir,b.f)])'
   write(unit, '(A)') '    :nrm([0.55,0.65,0.52]);'
   write(unit, '(A)') '  const lFill=nrm([-0.60,-0.25,0.75]),lRim=nrm([0.0,-0.55,-0.83]);'
   write(unit, '(A)') '  function drawList(trans){gl.useProgram(prM);gl.uniformMatrix4fv(locM.uProj,false,P);'
   write(unit, '(A)') '    gl.uniformMatrix4fv(locM.uView,false,V);gl.uniform3fv(locM.uKey,lKey);'
   write(unit, '(A)') '    gl.uniform3fv(locM.uFill,lFill);gl.uniform3fv(locM.uRim,lRim);'
   write(unit, '(A)') '    gl.uniform1f(locM.uClipOn,clip.active?1:0);gl.uniform3fv(locM.uClipO,clip.origin);'
   write(unit, '(A)') '    gl.uniform3fv(locM.uClipN,clip.normal);'
   write(unit, '(A)') '    if(trans){gl.enable(gl.BLEND);gl.blendFunc(gl.SRC_ALPHA,gl.ONE_MINUS_SRC_ALPHA);gl.depthMask(false);}'
   write(unit, '(A)') '    else{gl.disable(gl.BLEND);gl.depthMask(true);}'
   write(unit, '(A)') '    for(const o of meshes){const isT=o.m.alpha<0.999;if(isT!==trans)continue;'
   write(unit, '(A)') '      if(!u32Ext&&o.m.it===32)continue;'
   write(unit, '(A)') '      gl.uniform4f(locM.uMat,o.m.amb,o.m.dif,o.m.spc,o.m.shi);'
   write(unit, '(A)') '      gl.uniform1f(locM.uAlpha,o.m.alpha);gl.uniform1f(locM.uTwo,o.m.two?1:0);'
   write(unit, '(A)') '      gl.bindBuffer(gl.ARRAY_BUFFER,o.vb);gl.enableVertexAttribArray(locM.aPos);'
   write(unit, '(A)') '      gl.vertexAttribPointer(locM.aPos,3,gl.FLOAT,false,0,0);'
   write(unit, '(A)') '      gl.bindBuffer(gl.ARRAY_BUFFER,o.nb);gl.enableVertexAttribArray(locM.aNorm);'
   write(unit, '(A)') '      gl.vertexAttribPointer(locM.aNorm,3,gl.FLOAT,false,0,0);'
   write(unit, '(A)') '      gl.bindBuffer(gl.ARRAY_BUFFER,o.cb);gl.enableVertexAttribArray(locM.aCol);'
   write(unit, '(A)') '      gl.vertexAttribPointer(locM.aCol,3,gl.UNSIGNED_BYTE,true,0,0);'
   write(unit, '(A)') '      if(showEdges||o.m.edges){gl.enable(gl.POLYGON_OFFSET_FILL);gl.polygonOffset(1,1);}'
   write(unit, '(A)') '      gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER,o.ib);gl.drawElements(gl.TRIANGLES,o.count,o.glT,0);'
   write(unit, '(A)') '      gl.disable(gl.POLYGON_OFFSET_FILL);}}'
   write(unit, '(A)') '  drawList(false);'
   write(unit, '(A)') '  if(showEdges||meshes.some(o=>o.m.edges)||volLines){gl.useProgram(prL);'
   write(unit, '(A)') '    gl.uniformMatrix4fv(locL.uProj,false,P);gl.uniformMatrix4fv(locL.uView,false,V);'
   write(unit, '(A)') '    gl.uniform1f(locL.uClipOn,clip.active?1:0);gl.uniform3fv(locL.uClipO,clip.origin);'
   write(unit, '(A)') '    gl.uniform3fv(locL.uClipN,clip.normal);gl.depthMask(true);gl.disable(gl.BLEND);'
   write(unit, '(A)') '    for(const o of meshes){if(!(showEdges||o.m.edges))continue;'
   write(unit, '(A)') '      if(!u32Ext&&o.m.it===32)continue;'
   write(unit, '(A)') '      gl.uniform4f(locL.uCol,o.m.ec[0],o.m.ec[1],o.m.ec[2],1);'
   write(unit, '(A)') '      gl.bindBuffer(gl.ARRAY_BUFFER,o.vb);gl.enableVertexAttribArray(locL.aPos);'
   write(unit, '(A)') '      gl.vertexAttribPointer(locL.aPos,3,gl.FLOAT,false,0,0);'
   write(unit, '(A)') '      gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER,o.eb);gl.drawElements(gl.LINES,o.ecount,o.glT,0);}'
   write(unit, '(A)') '    if(volLines){gl.uniform1f(locL.uClipOn,0);gl.uniform4f(locL.uCol,0.95,0.55,0.12,1);'
   write(unit, '(A)') '      gl.bindBuffer(gl.ARRAY_BUFFER,volLines.b);gl.enableVertexAttribArray(locL.aPos);'
   write(unit, '(A)') '      gl.vertexAttribPointer(locL.aPos,3,gl.FLOAT,false,0,0);gl.drawArrays(gl.LINES,0,volLines.count);}}'
   write(unit, '(A)') '  drawList(true);gl.depthMask(true);'
   write(unit, '(A)') '  drawTriad(b);document.getElementById("cam-txt").textContent=camStr();}'
   write(unit, '(A)') 'function orbit(dx,dy){const b=camBasis(),off=sub(cam.pos,cam.focal);'
   write(unit, '(A)') '  const dist=Math.hypot(...off)||bDiag;'
   write(unit, '(A)') '  const az=-dx*0.007,el=dy*0.007;'
   write(unit, '(A)') '  const ca=Math.cos(az),sa=Math.sin(az);'
   write(unit, '(A)') '  let v=[off[0]*ca-off[1]*sa,off[0]*sa+off[1]*ca,off[2]];'
   write(unit, '(A)') '  const r2=nrm([b.r[0]*ca-b.r[1]*sa,b.r[0]*sa+b.r[1]*ca,b.r[2]]);'
   write(unit, '(A)') '  const ce=Math.cos(el),se=Math.sin(el);'
   write(unit, '(A)') '  const vr=dot(r2,v),cr=crs(r2,v);'
   write(unit, '(A)') '  v=[v[0]*ce+cr[0]*se+r2[0]*vr*(1-ce),v[1]*ce+cr[1]*se+r2[1]*vr*(1-ce),'
   write(unit, '(A)') '     v[2]*ce+cr[2]*se+r2[2]*vr*(1-ce)];'
   write(unit, '(A)') '  const vn=nrm(v);if(Math.abs(dot(vn,[0,0,1]))<0.995){cam.pos=add(cam.focal,scl(vn,dist));}}'
   write(unit, '(A)') 'function pan(dx,dy){const b=camBasis(),dist=Math.hypot(...sub(cam.focal,cam.pos))||bDiag;'
   write(unit, '(A)') '  const sc=dist*Math.tan(cam.fov*Math.PI/360)*2/Math.max(cvs.clientHeight,1);'
   write(unit, '(A)') '  const d=add(scl(b.r,-dx*sc),scl(b.u,dy*sc));cam.pos=add(cam.pos,d);cam.focal=add(cam.focal,d);}'
   write(unit, '(A)') 'let drag=null;'
   write(unit, '(A)') 'cvs.addEventListener("contextmenu",e=>e.preventDefault());'
   write(unit, '(A)') 'cvs.addEventListener("pointerdown",e=>{cvs.setPointerCapture(e.pointerId);'
   write(unit, '(A)') '  drag={x:e.clientX,y:e.clientY,pan:(e.button===2||e.shiftKey)};});'
   write(unit, '(A)') 'cvs.addEventListener("pointermove",e=>{if(!drag)return;'
   write(unit, '(A)') '  const dx=e.clientX-drag.x,dy=e.clientY-drag.y;drag.x=e.clientX;drag.y=e.clientY;'
   write(unit, '(A)') '  if(drag.pan)pan(dx,dy);else orbit(dx,dy);render();});'
   write(unit, '(A)') 'cvs.addEventListener("pointerup",()=>{drag=null;});'
   write(unit, '(A)') 'cvs.addEventListener("wheel",e=>{e.preventDefault();const f=Math.exp(e.deltaY*0.0012);'
   write(unit, '(A)') '  const off=sub(cam.pos,cam.focal);cam.pos=add(cam.focal,scl(off,Math.min(Math.max(f,0.2),5)));render();'
   write(unit, '(A)') '},{passive:false});'
   write(unit, '(A)') 'function setView(k){const dist=Math.hypot(...sub(cam.pos,cam.focal))||bDiag*1.6;'
   write(unit, '(A)') '  if(k==="reset"){cam={pos:[...S.camera.pos],focal:[...S.camera.focal],up:[...S.camera.up],'
   write(unit, '(A)') '    fov:S.camera.fov,ortho:S.camera.ortho};updateUI();render();return;}'
   write(unit, '(A)') '  const D={px:[1,0,0],nx:[-1,0,0],py:[0,1,0],ny:[0,-1,0],pz:[0,0,1],nz:[0,0,-1],iso:[1,-1,0.75]};'
   write(unit, '(A)') '  const d=nrm(D[k]);cam.focal=[...bCtr];cam.pos=add(bCtr,scl(d,dist));'
   write(unit, '(A)') '  cam.up=(k==="pz"||k==="nz")?[0,1,0]:[0,0,1];render();}'
   write(unit, '(A)') 'document.querySelectorAll("[data-v]").forEach(b=>b.addEventListener("click",()=>setView(b.dataset.v)));'
   write(unit, '(A)') 'const btnEdges=document.getElementById("btn-edges"),btnProj=document.getElementById("btn-proj");'
   write(unit, '(A)') 'const clipSld=document.getElementById("clip-sld"),clipVal=document.getElementById("clip-val");'
   write(unit, '(A)') 'function updateClip(){const idx=clip.axis==="x"?0:(clip.axis==="y"?1:2);'
   write(unit, '(A)') '  if(!clip.active){clipVal.textContent="Off";clipSld.disabled=true;return;}'
   write(unit, '(A)') '  clipSld.disabled=false;const t=Number(clipSld.value)/1000;'
   write(unit, '(A)') '  const v=bMin[idx]+t*(bMax[idx]-bMin[idx]);clip.origin=[...bCtr];clip.origin[idx]=v;'
   write(unit, '(A)') '  clip.normal=[0,0,0];clip.normal[idx]=clip.sign;'
   write(unit, '(A)') '  clipVal.textContent=clip.axis.toUpperCase()+(clip.sign>0?">=":"<=")+v.toPrecision(4);}'
   write(unit, '(A)') 'function updateUI(){btnEdges.classList.toggle("on",showEdges);'
   write(unit, '(A)') '  btnProj.textContent=cam.ortho?"Ortho":"Persp";btnProj.classList.toggle("on",cam.ortho);'
   write(unit, '(A)') '  document.querySelectorAll("[data-c]").forEach(b=>{'
   write(unit, '(A)') '    b.classList.toggle("on",(!clip.active&&b.dataset.c==="off")||(clip.active&&b.dataset.c===clip.axis));});'
   write(unit, '(A)') '  if(clip.active){const idx=clip.axis==="x"?0:(clip.axis==="y"?1:2);'
   write(unit, '(A)') '    const t=(clip.origin[idx]-bMin[idx])/Math.max(bMax[idx]-bMin[idx],1e-12);'
   write(unit, '(A)') '    clipSld.value=String(Math.round(Math.min(1,Math.max(0,t))*1000));clipSld.disabled=false;'
   write(unit, '(A)') '    clipVal.textContent=clip.axis.toUpperCase()+(clip.sign>0?">=":"<=")+clip.origin[idx].toPrecision(4);}'
   write(unit, '(A)') '  else{clipVal.textContent="Off";clipSld.disabled=true;}}'
   write(unit, '(A)') 'btnEdges.addEventListener("click",()=>{showEdges=!showEdges;updateUI();render();});'
   write(unit, '(A)') 'btnProj.addEventListener("click",()=>{cam.ortho=!cam.ortho;updateUI();render();});'
   write(unit, '(A)') 'document.querySelectorAll("[data-c]").forEach(b=>b.addEventListener("click",()=>{'
   write(unit, '(A)') '  if(b.dataset.c==="off"){clip.active=false;}else{clip.active=true;clip.axis=b.dataset.c;updateClip();}'
   write(unit, '(A)') '  updateUI();render();}));'
   write(unit, '(A)') 'document.getElementById("btn-cflip").addEventListener("click",()=>{'
   write(unit, '(A)') '  if(!clip.active)return;clip.sign=-clip.sign;updateClip();render();});'
   write(unit, '(A)') 'clipSld.addEventListener("input",()=>{updateClip();render();});'
   write(unit, '(A)') 'document.getElementById("btn-fold").addEventListener("click",()=>{'
   write(unit, '(A)') '  document.getElementById("controls").classList.toggle("collapsed");});'
   write(unit, '(A)') 'document.getElementById("btn-copy").addEventListener("click",()=>{const t=camStr();'
   write(unit, '(A)') '  if(navigator.clipboard)navigator.clipboard.writeText(t).catch(()=>{});'
   write(unit, '(A)') '  const btn=document.getElementById("btn-copy");btn.textContent="Copied!";'
   write(unit, '(A)') '  setTimeout(()=>btn.textContent="Copy camera",1200);});'
   write(unit, '(A)') 'document.getElementById("btn-shot").addEventListener("click",()=>{render();'
   write(unit, '(A)') '  const a=document.createElement("a");a.download="scene3d.png";'
   write(unit, '(A)') '  a.href=cvs.toDataURL("image/png");a.click();});'
   write(unit, '(A)') 'window.addEventListener("keydown",e=>{'
   write(unit, '(A)') '  if(e.key==="e"||e.key==="E"){showEdges=!showEdges;updateUI();render();}'
   write(unit, '(A)') '  else if(e.key==="r"||e.key==="R"){setView("reset");}});'
   write(unit, '(A)') 'window.addEventListener("resize",render);'
   write(unit, '(A)') 'updateUI();render();'
   write(unit, '(A)') '})();'
   write(unit, '(A)') '</script>'
   endsubroutine write_webgl_script

   subroutine write_webgl_grid_script(unit)
   !< Emit single-context (`gl.scissor`/`gl.viewport`) synchronized multi-viewport WebGL JS (zero CDN).
   integer(I4P), intent(in) :: unit

   write(unit, '(A)') '<script>'
   write(unit, '(A)') '(function(){'
   write(unit, '(A)') '"use strict";'
   write(unit, '(A)') 'const G=JSON.parse(document.getElementById("fs3d-grid-data").textContent);'
   write(unit, '(A)') 'const cvs=document.getElementById("gl");'
   write(unit, '(A)') 'const ov=document.getElementById("grid-ov");'
   write(unit, '(A)') 'const gl=cvs.getContext("webgl2",{antialias:true,preserveDrawingBuffer:true})||'
   write(unit, '(A)') '  cvs.getContext("webgl",{antialias:true,preserveDrawingBuffer:true});'
   write(unit, '(A)') 'if(!gl){const e=document.getElementById("err-box");e.style.display="flex";'
   write(unit, '(A)') '  e.textContent="WebGL is unavailable in this browser.";return;}'
   write(unit, '(A)') 'const isGL2=(typeof WebGL2RenderingContext!=="undefined"&&gl instanceof WebGL2RenderingContext);'
   write(unit, '(A)') 'const u32Ext=isGL2?true:gl.getExtension("OES_element_index_uint");'
   write(unit, '(A)') 'function b64Bytes(s){const bin=atob(s);const a=new Uint8Array(bin.length);'
   write(unit, '(A)') '  for(let i=0;i<bin.length;i++)a[i]=bin.charCodeAt(i);return a;}'
   write(unit, '(A)') 'function mkSh(type,src){const sh=gl.createShader(type);gl.shaderSource(sh,src);gl.compileShader(sh);'
   write(unit, '(A)') '  if(!gl.getShaderParameter(sh,gl.COMPILE_STATUS))throw new Error(gl.getShaderInfoLog(sh));return sh;}'
   write(unit, '(A)') 'function mkPr(vs,fs){const p=gl.createProgram();gl.attachShader(p,mkSh(gl.VERTEX_SHADER,vs));'
   write(unit, '(A)') '  gl.attachShader(p,mkSh(gl.FRAGMENT_SHADER,fs));gl.linkProgram(p);'
   write(unit, '(A)') '  if(!gl.getProgramParameter(p,gl.LINK_STATUS))throw new Error(gl.getProgramInfoLog(p));return p;}'
   write(unit, '(A)') 'const VS_M=`attribute vec3 aPos;attribute vec3 aNorm;attribute vec3 aCol;'
   write(unit, '(A)') 'uniform mat4 uProj,uView;varying vec3 vWP,vVN,vCol;'
   write(unit, '(A)') 'void main(){vWP=aPos;vec4 vp=uView*vec4(aPos,1.0);'
   write(unit, '(A)') 'vVN=normalize((uView*vec4(aNorm,0.0)).xyz);vCol=aCol;gl_Position=uProj*vp;}`;'
   write(unit, '(A)') 'const FS_M=`precision highp float;varying vec3 vWP,vVN,vCol;'
   write(unit, '(A)') 'uniform vec3 uKey,uFill,uRim,uClipO,uClipN;uniform vec4 uMat;uniform float uAlpha,uTwo,uClipOn;'
   write(unit, '(A)') 'void main(){if(uClipOn>0.5&&dot(vWP-uClipO,uClipN)<0.0)discard;'
   write(unit, '(A)') 'vec3 N=normalize(vVN);vec3 V=vec3(0.0,0.0,1.0);if(uTwo>0.5&&dot(N,V)<0.0)N=-N;'
   write(unit, '(A)') 'float d1=max(0.0,dot(N,uKey));float d2=max(0.0,dot(N,uFill));float rm=max(0.0,dot(N,uRim));'
   write(unit, '(A)') 'vec3 H=normalize(uKey+V);float nh=max(0.0,dot(N,H));'
   write(unit, '(A)') 'float sp=(d1>0.0&&nh>0.001)?uMat.z*pow(nh,uMat.w):0.0;'
   write(unit, '(A)') 'float lit=uMat.x+uMat.y*(0.78*d1+0.22*d2)+0.08*rm;'
   write(unit, '(A)') 'vec3 c=clamp(vCol*lit+vec3(sp),0.0,1.0);gl_FragColor=vec4(c,uAlpha);}`;'
   write(unit, '(A)') 'const VS_L=`attribute vec3 aPos;uniform mat4 uProj,uView;varying vec3 vWP;'
   write(unit, '(A)') 'void main(){vWP=aPos;gl_Position=uProj*uView*vec4(aPos,1.0);}`;'
   write(unit, '(A)') 'const FS_L=`precision highp float;varying vec3 vWP;uniform vec4 uCol;'
   write(unit, '(A)') 'uniform vec3 uClipO,uClipN;uniform float uClipOn;'
   write(unit, '(A)') 'void main(){if(uClipOn>0.5&&dot(vWP-uClipO,uClipN)<0.0)discard;gl_FragColor=uCol;}`;'
   write(unit, '(A)') 'const prM=mkPr(VS_M,FS_M),prL=mkPr(VS_L,FS_L);'
   write(unit, '(A)') 'const locM={aPos:gl.getAttribLocation(prM,"aPos"),aNorm:gl.getAttribLocation(prM,"aNorm"),'
   write(unit, '(A)') '  aCol:gl.getAttribLocation(prM,"aCol"),uProj:gl.getUniformLocation(prM,"uProj"),'
   write(unit, '(A)') '  uView:gl.getUniformLocation(prM,"uView"),uKey:gl.getUniformLocation(prM,"uKey"),'
   write(unit, '(A)') '  uFill:gl.getUniformLocation(prM,"uFill"),uRim:gl.getUniformLocation(prM,"uRim"),'
   write(unit, '(A)') '  uMat:gl.getUniformLocation(prM,"uMat"),uAlpha:gl.getUniformLocation(prM,"uAlpha"),'
   write(unit, '(A)') '  uTwo:gl.getUniformLocation(prM,"uTwo"),uClipOn:gl.getUniformLocation(prM,"uClipOn"),'
   write(unit, '(A)') '  uClipO:gl.getUniformLocation(prM,"uClipO"),uClipN:gl.getUniformLocation(prM,"uClipN")};'
   write(unit, '(A)') 'const locL={aPos:gl.getAttribLocation(prL,"aPos"),uProj:gl.getUniformLocation(prL,"uProj"),'
   write(unit, '(A)') '  uView:gl.getUniformLocation(prL,"uView"),uCol:gl.getUniformLocation(prL,"uCol"),'
   write(unit, '(A)') '  uClipOn:gl.getUniformLocation(prL,"uClipOn"),uClipO:gl.getUniformLocation(prL,"uClipO"),'
   write(unit, '(A)') '  uClipN:gl.getUniformLocation(prL,"uClipN")};'
   write(unit, '(A)') 'function buildMeshes(list){return list.map(m=>{'
   write(unit, '(A)') '  const vb=gl.createBuffer();gl.bindBuffer(gl.ARRAY_BUFFER,vb);'
   write(unit, '(A)') '  gl.bufferData(gl.ARRAY_BUFFER,new Float32Array(b64Bytes(m.v).buffer),gl.STATIC_DRAW);'
   write(unit, '(A)') '  const nb=gl.createBuffer();gl.bindBuffer(gl.ARRAY_BUFFER,nb);'
   write(unit, '(A)') '  gl.bufferData(gl.ARRAY_BUFFER,new Float32Array(b64Bytes(m.n).buffer),gl.STATIC_DRAW);'
   write(unit, '(A)') '  const cb=gl.createBuffer();gl.bindBuffer(gl.ARRAY_BUFFER,cb);'
   write(unit, '(A)') '  gl.bufferData(gl.ARRAY_BUFFER,b64Bytes(m.c),gl.STATIC_DRAW);'
   write(unit, '(A)') '  const ibBytes=b64Bytes(m.i);'
   write(unit, '(A)') '  const idxArr=(m.it===16)?new Uint16Array(ibBytes.buffer):new Uint32Array(ibBytes.buffer);'
   write(unit, '(A)') '  const ib=gl.createBuffer();gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER,ib);'
   write(unit, '(A)') '  gl.bufferData(gl.ELEMENT_ARRAY_BUFFER,idxArr,gl.STATIC_DRAW);'
   write(unit, '(A)') '  const eArr=(m.it===16)?new Uint16Array(m.nt*6):new Uint32Array(m.nt*6);'
   write(unit, '(A)') '  for(let t=0;t<m.nt;t++){const a=idxArr[3*t],b=idxArr[3*t+1],c=idxArr[3*t+2];'
   write(unit, '(A)') '    eArr[6*t]=a;eArr[6*t+1]=b;eArr[6*t+2]=b;eArr[6*t+3]=c;eArr[6*t+4]=c;eArr[6*t+5]=a;}'
   write(unit, '(A)') '  const eb=gl.createBuffer();gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER,eb);'
   write(unit, '(A)') '  gl.bufferData(gl.ELEMENT_ARRAY_BUFFER,eArr,gl.STATIC_DRAW);'
   write(unit, '(A)') '  return {m,vb,nb,cb,ib,eb,glT:(m.it===16)?gl.UNSIGNED_SHORT:gl.UNSIGNED_INT,'
   write(unit, '(A)') '    count:m.nt*3,ecount:m.nt*6};});}'
   write(unit, '(A)') 'const panels=G.panels.map(p=>({r:p.r,c:p.c,label:p.label,bg:p.bg,bmin:p.bmin,bmax:p.bmax,'
   write(unit, '(A)') '  light:p.light,initCam:p.camera,cam:{pos:[...p.camera.pos],focal:[...p.camera.focal],'
   write(unit, '(A)') '  up:[...p.camera.up],fov:p.camera.fov,ortho:p.camera.ortho},meshes:buildMeshes(p.meshes)}));'
   write(unit, '(A)') 'const cells=[];'
   write(unit, '(A)') 'for(let r=1;r<=G.rows;r++){for(let c=1;c<=G.cols;c++){'
   write(unit, '(A)') '  const d=document.createElement("div");d.className="gcell";'
   write(unit, '(A)') '  const p=panels.find(x=>x.r===r&&x.c===c);'
   write(unit, '(A)') '  if(p&&p.label){const l=document.createElement("div");l.className="plbl";'
   write(unit, '(A)') '    l.textContent=p.label;d.appendChild(l);}'
   write(unit, '(A)') '  ov.appendChild(d);cells.push({r,c,el:d,p});}}'
   write(unit, '(A)') 'function sub(a,b){return [a[0]-b[0],a[1]-b[1],a[2]-b[2]];}'
   write(unit, '(A)') 'function add(a,b){return [a[0]+b[0],a[1]+b[1],a[2]+b[2]];}'
   write(unit, '(A)') 'function scl(a,s){return [a[0]*s,a[1]*s,a[2]*s];}'
   write(unit, '(A)') 'function dot(a,b){return a[0]*b[0]+a[1]*b[1]+a[2]*b[2];}'
   write(unit, '(A)') 'function crs(a,b){return [a[1]*b[2]-a[2]*b[1],a[2]*b[0]-a[0]*b[2],a[0]*b[1]-a[1]*b[0]];}'
   write(unit, '(A)') 'function nrm(a){const l=Math.hypot(a[0],a[1],a[2])||1;return [a[0]/l,a[1]/l,a[2]/l];}'
   write(unit, '(A)') 'const bMin=G.bmin,bMax=G.bmax;'
   write(unit, '(A)') 'const bCtr=[0.5*(bMin[0]+bMax[0]),0.5*(bMin[1]+bMax[1]),0.5*(bMin[2]+bMax[2])];'
   write(unit, '(A)') 'const bDiag=Math.hypot(bMax[0]-bMin[0],bMax[1]-bMin[1],bMax[2]-bMin[2])||1;'
   write(unit, '(A)') 'let syncCam=!!G.sync,showEdges=false,activeIdx=0;'
   write(unit, '(A)') 'let clip={active:false,axis:"x",sign:1,origin:[...bCtr],normal:[1,0,0]};'
   write(unit, '(A)') 'function camBasis(cam){const f=nrm(sub(cam.focal,cam.pos));let r=crs(f,cam.up);'
   write(unit, '(A)') '  if(Math.hypot(...r)<1e-6)r=crs(f,Math.abs(f[2])<0.9?[0,0,1]:[0,1,0]);'
   write(unit, '(A)') '  r=nrm(r);const u=nrm(crs(r,f));return {r,u,f};}'
   write(unit, '(A)') 'function viewMat(cam,b){const p=cam.pos,r=b.r,u=b.u,f=b.f;'
   write(unit, '(A)') '  return new Float32Array([r[0],u[0],-f[0],0, r[1],u[1],-f[1],0, r[2],u[2],-f[2],0,'
   write(unit, '(A)') '    -dot(r,p),-dot(u,p),dot(f,p),1]);}'
   write(unit, '(A)') 'function projMat(cam,w,h){const asp=w/Math.max(h,1);'
   write(unit, '(A)') '  const dist=Math.hypot(...sub(cam.focal,cam.pos))||bDiag;'
   write(unit, '(A)') '  const zn=Math.max(1e-4,Math.min(dist*0.002,bDiag*0.002));'
   write(unit, '(A)') '  const zf=Math.max(dist+bDiag*4,bDiag*20);'
   write(unit, '(A)') '  if(cam.ortho){const sh=dist*Math.tan(cam.fov*Math.PI/360),sw=sh*asp;'
   write(unit, '(A)') '    return new Float32Array([1/sw,0,0,0, 0,1/sh,0,0, 0,0,-2/(zf-zn),0, 0,0,-(zf+zn)/(zf-zn),1]);}'
   write(unit, '(A)') '  const fy=1/Math.tan(cam.fov*Math.PI/360);'
   write(unit, '(A)') '  return new Float32Array([fy/asp,0,0,0, 0,fy,0,0, 0,0,(zf+zn)/(zn-zf),-1, 0,0,2*zf*zn/(zn-zf),0]);}'
   write(unit, '(A)') 'function fmt3(v){return v.map(x=>Number(x.toPrecision(5))).join(" ");}'
   write(unit, '(A)') 'function camStr(p){const c=p.cam;return (p.label?("["+p.label+"] "):"")+'
   write(unit, '(A)') '  "camera pos "+fmt3(c.pos)+" focal "+fmt3(c.focal)+" up "+fmt3(c.up)+'
   write(unit, '(A)') '  " fov "+Number(c.fov.toPrecision(4))+(c.ortho?" ortho":"");}'
   write(unit, '(A)') 'function resize(){const dpr=Math.min(window.devicePixelRatio||1,2);'
   write(unit, '(A)') '  const w=Math.max(1,Math.floor(cvs.clientWidth*dpr)),h=Math.max(1,Math.floor(cvs.clientHeight*dpr));'
   write(unit, '(A)') '  if(cvs.width!==w||cvs.height!==h){cvs.width=w;cvs.height=h;}}'
   write(unit, '(A)') 'function render(){resize();gl.disable(gl.SCISSOR_TEST);'
   write(unit, '(A)') '  gl.clearColor(G.bg[0],G.bg[1],G.bg[2],1);gl.clear(gl.COLOR_BUFFER_BIT|gl.DEPTH_BUFFER_BIT);'
   write(unit, '(A)') '  gl.enable(gl.SCISSOR_TEST);gl.enable(gl.DEPTH_TEST);gl.depthFunc(gl.LESS);'
   write(unit, '(A)') '  const cw=Math.floor(cvs.width/G.cols),ch=Math.floor(cvs.height/G.rows);'
   write(unit, '(A)') '  for(const p of panels){'
   write(unit, '(A)') '    const vx=(p.c-1)*cw,vy=(G.rows-p.r)*ch;'
   write(unit, '(A)') '    const vw=(p.c===G.cols)?(cvs.width-vx):cw,vh=(p.r===1)?(cvs.height-vy):ch;'
   write(unit, '(A)') '    gl.viewport(vx,vy,vw,vh);gl.scissor(vx,vy,vw,vh);'
   write(unit, '(A)') '    gl.clearColor(p.bg[0],p.bg[1],p.bg[2],1);gl.clear(gl.COLOR_BUFFER_BIT|gl.DEPTH_BUFFER_BIT);'
   write(unit, '(A)') '    const b=camBasis(p.cam),V=viewMat(p.cam,b),P=projMat(p.cam,vw,vh);'
   write(unit, '(A)') '    const lKey=p.light.custom?nrm([dot(p.light.dir,b.r),dot(p.light.dir,b.u),-dot(p.light.dir,b.f)])'
   write(unit, '(A)') '      :nrm([0.55,0.65,0.52]);'
   write(unit, '(A)') '    const lFill=nrm([-0.60,-0.25,0.75]),lRim=nrm([0.0,-0.55,-0.83]);'
   write(unit, '(A)') '    function drawList(trans){gl.useProgram(prM);gl.uniformMatrix4fv(locM.uProj,false,P);'
   write(unit, '(A)') '      gl.uniformMatrix4fv(locM.uView,false,V);gl.uniform3fv(locM.uKey,lKey);'
   write(unit, '(A)') '      gl.uniform3fv(locM.uFill,lFill);gl.uniform3fv(locM.uRim,lRim);'
   write(unit, '(A)') '      gl.uniform1f(locM.uClipOn,clip.active?1:0);gl.uniform3fv(locM.uClipO,clip.origin);'
   write(unit, '(A)') '      gl.uniform3fv(locM.uClipN,clip.normal);'
   write(unit, '(A)') '      if(trans){gl.enable(gl.BLEND);gl.blendFunc(gl.SRC_ALPHA,gl.ONE_MINUS_SRC_ALPHA);gl.depthMask(false);}'
   write(unit, '(A)') '      else{gl.disable(gl.BLEND);gl.depthMask(true);}'
   write(unit, '(A)') '      for(const o of p.meshes){const isT=o.m.alpha<0.999;if(isT!==trans)continue;'
   write(unit, '(A)') '        if(!u32Ext&&o.m.it===32)continue;'
   write(unit, '(A)') '        gl.uniform4f(locM.uMat,o.m.amb,o.m.dif,o.m.spc,o.m.shi);'
   write(unit, '(A)') '        gl.uniform1f(locM.uAlpha,o.m.alpha);gl.uniform1f(locM.uTwo,o.m.two?1:0);'
   write(unit, '(A)') '        gl.bindBuffer(gl.ARRAY_BUFFER,o.vb);gl.enableVertexAttribArray(locM.aPos);'
   write(unit, '(A)') '        gl.vertexAttribPointer(locM.aPos,3,gl.FLOAT,false,0,0);'
   write(unit, '(A)') '        gl.bindBuffer(gl.ARRAY_BUFFER,o.nb);gl.enableVertexAttribArray(locM.aNorm);'
   write(unit, '(A)') '        gl.vertexAttribPointer(locM.aNorm,3,gl.FLOAT,false,0,0);'
   write(unit, '(A)') '        gl.bindBuffer(gl.ARRAY_BUFFER,o.cb);gl.enableVertexAttribArray(locM.aCol);'
   write(unit, '(A)') '        gl.vertexAttribPointer(locM.aCol,3,gl.UNSIGNED_BYTE,true,0,0);'
   write(unit, '(A)') '        if(showEdges||o.m.edges){gl.enable(gl.POLYGON_OFFSET_FILL);gl.polygonOffset(1,1);}'
   write(unit, '(A)') '        gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER,o.ib);gl.drawElements(gl.TRIANGLES,o.count,o.glT,0);'
   write(unit, '(A)') '        gl.disable(gl.POLYGON_OFFSET_FILL);}}'
   write(unit, '(A)') '    drawList(false);'
   write(unit, '(A)') '    if(showEdges||p.meshes.some(o=>o.m.edges)){gl.useProgram(prL);'
   write(unit, '(A)') '      gl.uniformMatrix4fv(locL.uProj,false,P);gl.uniformMatrix4fv(locL.uView,false,V);'
   write(unit, '(A)') '      gl.uniform1f(locL.uClipOn,clip.active?1:0);gl.uniform3fv(locL.uClipO,clip.origin);'
   write(unit, '(A)') '      gl.uniform3fv(locL.uClipN,clip.normal);gl.depthMask(true);gl.disable(gl.BLEND);'
   write(unit, '(A)') '      for(const o of p.meshes){if(!(showEdges||o.m.edges))continue;'
   write(unit, '(A)') '        if(!u32Ext&&o.m.it===32)continue;'
   write(unit, '(A)') '        gl.uniform4f(locL.uCol,o.m.ec[0],o.m.ec[1],o.m.ec[2],1);'
   write(unit, '(A)') '        gl.bindBuffer(gl.ARRAY_BUFFER,o.vb);gl.enableVertexAttribArray(locL.aPos);'
   write(unit, '(A)') '        gl.vertexAttribPointer(locL.aPos,3,gl.FLOAT,false,0,0);'
   write(unit, '(A)') '        gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER,o.eb);gl.drawElements(gl.LINES,o.ecount,o.glT,0);}}'
   write(unit, '(A)') '    drawList(true);gl.depthMask(true);}'
   write(unit, '(A)') '  gl.disable(gl.SCISSOR_TEST);'
   write(unit, '(A)') '  if(panels[activeIdx])document.getElementById("cam-txt").textContent=camStr(panels[activeIdx]);}'
   write(unit, '(A)') 'function orbitOne(cam,dx,dy){const b=camBasis(cam),off=sub(cam.pos,cam.focal);'
   write(unit, '(A)') '  const dist=Math.hypot(...off)||bDiag;const az=-dx*0.007,el=dy*0.007;'
   write(unit, '(A)') '  const ca=Math.cos(az),sa=Math.sin(az);'
   write(unit, '(A)') '  let v=[off[0]*ca-off[1]*sa,off[0]*sa+off[1]*ca,off[2]];'
   write(unit, '(A)') '  const r2=nrm([b.r[0]*ca-b.r[1]*sa,b.r[0]*sa+b.r[1]*ca,b.r[2]]);'
   write(unit, '(A)') '  const ce=Math.cos(el),se=Math.sin(el);const vr=dot(r2,v),cr=crs(r2,v);'
   write(unit, '(A)') '  v=[v[0]*ce+cr[0]*se+r2[0]*vr*(1-ce),v[1]*ce+cr[1]*se+r2[1]*vr*(1-ce),'
   write(unit, '(A)') '     v[2]*ce+cr[2]*se+r2[2]*vr*(1-ce)];'
   write(unit, '(A)') '  cam.pos=add(cam.focal,scl(nrm(v),dist));}'
   write(unit, '(A)') 'function panOne(cam,dx,dy){const b=camBasis(cam),dist=Math.hypot(...sub(cam.focal,cam.pos))||bDiag;'
   write(unit, '(A)') '  const sc=dist*Math.tan(cam.fov*Math.PI/360)*2/Math.max(cvs.clientHeight/G.rows,1);'
   write(unit, '(A)') '  const d=add(scl(b.r,-dx*sc),scl(b.u,dy*sc));cam.pos=add(cam.pos,d);cam.focal=add(cam.focal,d);}'
   write(unit, '(A)') 'function pickPanel(x,y){const c=Math.min(G.cols,Math.max(1,Math.floor(x/(cvs.clientWidth/G.cols))+1));'
   write(unit, '(A)') '  const r=Math.min(G.rows,Math.max(1,Math.floor(y/(cvs.clientHeight/G.rows))+1));'
   write(unit, '(A)') '  const i=panels.findIndex(p=>p.r===r&&p.c===c);return i>=0?i:0;}'
   write(unit, '(A)') 'function setActive(idx){activeIdx=idx;'
   write(unit, '(A)') '  cells.forEach(x=>x.el.classList.toggle("act",x.p===panels[activeIdx]));}'
   write(unit, '(A)') 'let drag=null;'
   write(unit, '(A)') 'cvs.addEventListener("contextmenu",e=>e.preventDefault());'
   write(unit, '(A)') 'cvs.addEventListener("pointerdown",e=>{setActive(pickPanel(e.clientX,e.clientY));'
   write(unit, '(A)') '  cvs.setPointerCapture(e.pointerId);'
   write(unit, '(A)') '  drag={x:e.clientX,y:e.clientY,pan:(e.button===2||e.shiftKey)};render();});'
   write(unit, '(A)') 'cvs.addEventListener("pointermove",e=>{if(!drag)return;'
   write(unit, '(A)') '  const dx=e.clientX-drag.x,dy=e.clientY-drag.y;drag.x=e.clientX;drag.y=e.clientY;'
   write(unit, '(A)') '  const targets=syncCam?panels:[panels[activeIdx]];'
   write(unit, '(A)') '  for(const p of targets){if(!p)continue;if(drag.pan)panOne(p.cam,dx,dy);else orbitOne(p.cam,dx,dy);}'
   write(unit, '(A)') '  render();});'
   write(unit, '(A)') 'cvs.addEventListener("pointerup",()=>{drag=null;});'
   write(unit, '(A)') 'cvs.addEventListener("wheel",e=>{e.preventDefault();setActive(pickPanel(e.clientX,e.clientY));'
   write(unit, '(A)') '  const f=Math.min(Math.max(Math.exp(e.deltaY*0.0012),0.2),5);'
   write(unit, '(A)') '  const targets=syncCam?panels:[panels[activeIdx]];'
   write(unit, '(A)') '  for(const p of targets){if(!p)continue;const off=sub(p.cam.pos,p.cam.focal);'
   write(unit, '(A)') '    p.cam.pos=add(p.cam.focal,scl(off,f));}render();},{passive:false});'
   write(unit, '(A)') 'const btnLink=document.getElementById("btn-link"),btnEdges=document.getElementById("btn-edges");'
   write(unit, '(A)') 'const btnProj=document.getElementById("btn-proj"),clipSld=document.getElementById("clip-sld");'
   write(unit, '(A)') 'const clipVal=document.getElementById("clip-val");'
   write(unit, '(A)') 'function updateClip(){const idx=clip.axis==="x"?0:(clip.axis==="y"?1:2);'
   write(unit, '(A)') '  if(!clip.active){clipVal.textContent="Off";clipSld.disabled=true;return;}'
   write(unit, '(A)') '  clipSld.disabled=false;const t=Number(clipSld.value)/1000;'
   write(unit, '(A)') '  const v=bMin[idx]+t*(bMax[idx]-bMin[idx]);clip.origin=[...bCtr];clip.origin[idx]=v;'
   write(unit, '(A)') '  clip.normal=[0,0,0];clip.normal[idx]=clip.sign;'
   write(unit, '(A)') '  clipVal.textContent=clip.axis.toUpperCase()+(clip.sign>0?">=":"<=")+v.toPrecision(4);}'
   write(unit, '(A)') 'function updateUI(){btnLink.classList.toggle("on",syncCam);btnEdges.classList.toggle("on",showEdges);'
   write(unit, '(A)') '  const isO=panels[activeIdx]?panels[activeIdx].cam.ortho:false;'
   write(unit, '(A)') '  btnProj.textContent=isO?"Ortho":"Persp";btnProj.classList.toggle("on",isO);'
   write(unit, '(A)') '  document.querySelectorAll("[data-c]").forEach(b=>{'
   write(unit, '(A)') '    b.classList.toggle("on",'
   write(unit, '(A)') '      (!clip.active&&b.dataset.c==="off")||(clip.active&&b.dataset.c===clip.axis));});}'
   write(unit, '(A)') 'function resetAll(){for(const p of panels){p.cam={pos:[...p.initCam.pos],focal:[...p.initCam.focal],'
   write(unit, '(A)') '  up:[...p.initCam.up],fov:p.initCam.fov,ortho:p.initCam.ortho};}updateUI();render();}'
   write(unit, '(A)') 'btnLink.addEventListener("click",()=>{syncCam=!syncCam;updateUI();});'
   write(unit, '(A)') 'document.getElementById("btn-reset").addEventListener("click",resetAll);'
   write(unit, '(A)') 'btnEdges.addEventListener("click",()=>{showEdges=!showEdges;updateUI();render();});'
   write(unit, '(A)') 'btnProj.addEventListener("click",()=>{const o=!(panels[activeIdx]&&panels[activeIdx].cam.ortho);'
   write(unit, '(A)') '  for(const p of (syncCam?panels:[panels[activeIdx]])){if(p)p.cam.ortho=o;}updateUI();render();});'
   write(unit, '(A)') 'document.querySelectorAll("[data-c]").forEach(b=>b.addEventListener("click",()=>{'
   write(unit, '(A)') '  if(b.dataset.c==="off"){clip.active=false;}else{clip.active=true;clip.axis=b.dataset.c;}'
   write(unit, '(A)') '  updateClip();updateUI();render();}));'
   write(unit, '(A)') 'document.getElementById("btn-cflip").addEventListener("click",()=>{'
   write(unit, '(A)') '  if(!clip.active)return;clip.sign=-clip.sign;updateClip();render();});'
   write(unit, '(A)') 'clipSld.addEventListener("input",()=>{updateClip();render();});'
   write(unit, '(A)') 'document.getElementById("btn-fold").addEventListener("click",()=>{'
   write(unit, '(A)') '  document.getElementById("controls").classList.toggle("collapsed");});'
   write(unit, '(A)') 'document.getElementById("btn-copy").addEventListener("click",()=>{if(!panels[activeIdx])return;'
   write(unit, '(A)') '  const t=camStr(panels[activeIdx]);if(navigator.clipboard)navigator.clipboard.writeText(t).catch(()=>{});'
   write(unit, '(A)') '  const btn=document.getElementById("btn-copy");btn.textContent="Copied!";'
   write(unit, '(A)') '  setTimeout(()=>btn.textContent="Copy camera",1200);});'
   write(unit, '(A)') 'document.getElementById("btn-shot").addEventListener("click",()=>{render();'
   write(unit, '(A)') '  const a=document.createElement("a");a.download="scene3d_grid.png";'
   write(unit, '(A)') '  a.href=cvs.toDataURL("image/png");a.click();});'
   write(unit, '(A)') 'window.addEventListener("keydown",e=>{'
   write(unit, '(A)') '  if(e.key==="e"||e.key==="E"){showEdges=!showEdges;updateUI();render();}'
   write(unit, '(A)') '  else if(e.key==="l"||e.key==="L"){syncCam=!syncCam;updateUI();}'
   write(unit, '(A)') '  else if(e.key==="r"||e.key==="R"){resetAll();}});'
   write(unit, '(A)') 'window.addEventListener("resize",render);'
   write(unit, '(A)') 'setActive(0);updateUI();render();'
   write(unit, '(A)') '})();'
   write(unit, '(A)') '</script>'
   endsubroutine write_webgl_grid_script

   !--- Binary Packers & Deterministic Formatters ----------------------------------------------------------------------

   subroutine pack_r4_vec3(arr, n, bytes)
   real(R4P),                 intent(in)  :: arr(:,:)
   integer(I4P),              intent(in)  :: n
   integer(I1P), allocatable, intent(out) :: bytes(:)
   integer(I4P)                           :: i, k, p
   integer(I1P)                           :: b4(4)

   allocate(bytes(12_I4P * max(n, 0_I4P)))
   p = 0_I4P
   do i = 1_I4P, n
      do k = 1_I4P, 3_I4P
         b4 = transfer(arr(k, i), b4)
         bytes(p + 1_I4P:p + 4_I4P) = b4
         p = p + 4_I4P
      enddo
   enddo
   endsubroutine pack_r4_vec3

   subroutine pack_u8_vec3(arr, n, bytes)
   integer(I1P),              intent(in)  :: arr(:,:)
   integer(I4P),              intent(in)  :: n
   integer(I1P), allocatable, intent(out) :: bytes(:)
   integer(I4P)                           :: i, p

   allocate(bytes(3_I4P * max(n, 0_I4P)))
   p = 0_I4P
   do i = 1_I4P, n
      bytes(p + 1_I4P) = arr(1, i)
      bytes(p + 2_I4P) = arr(2, i)
      bytes(p + 3_I4P) = arr(3, i)
      p = p + 3_I4P
   enddo
   endsubroutine pack_u8_vec3

   subroutine pack_u16_tri(tris, nt, bytes)
   integer(I4P),              intent(in)  :: tris(:,:)
   integer(I4P),              intent(in)  :: nt
   integer(I1P), allocatable, intent(out) :: bytes(:)
   integer(I4P)                           :: t, k, p, v, lo, hi

   allocate(bytes(6_I4P * max(nt, 0_I4P)))
   p = 0_I4P
   do t = 1_I4P, nt
      do k = 1_I4P, 3_I4P
         v = max(0_I4P, tris(k, t) - 1_I4P)
         lo = iand(v, 255_I4P)
         hi = iand(shiftr(v, 8), 255_I4P)
         bytes(p + 1_I4P) = u8_byte(lo)
         bytes(p + 2_I4P) = u8_byte(hi)
         p = p + 2_I4P
      enddo
   enddo
   endsubroutine pack_u16_tri

   subroutine pack_u32_tri(tris, nt, bytes)
   integer(I4P),              intent(in)  :: tris(:,:)
   integer(I4P),              intent(in)  :: nt
   integer(I1P), allocatable, intent(out) :: bytes(:)
   integer(I4P)                           :: t, k, p, v

   allocate(bytes(12_I4P * max(nt, 0_I4P)))
   p = 0_I4P
   do t = 1_I4P, nt
      do k = 1_I4P, 3_I4P
         v = max(0_I4P, tris(k, t) - 1_I4P)
         bytes(p + 1_I4P) = u8_byte(iand(v, 255_I4P))
         bytes(p + 2_I4P) = u8_byte(iand(shiftr(v, 8), 255_I4P))
         bytes(p + 3_I4P) = u8_byte(iand(shiftr(v, 16), 255_I4P))
         bytes(p + 4_I4P) = u8_byte(iand(shiftr(v, 24), 255_I4P))
         p = p + 4_I4P
      enddo
   enddo
   endsubroutine pack_u32_tri

   elemental function u8_byte(v) result(b)
   integer(I4P), intent(in) :: v
   integer(I1P)             :: b

   b = int(v - merge(256_I4P, 0_I4P, v > 127_I4P), I1P)
   endfunction u8_byte

   pure function fmt_bool(v) result(s)
   logical, intent(in)           :: v
   character(len=:), allocatable :: s

   if (v) then
      s = 'true'
   else
      s = 'false'
   endif
   endfunction fmt_bool

   pure function fmt_r4(v) result(s)
   real(R4P), intent(in)         :: v
   character(len=:), allocatable :: s
   character(len=32)             :: buf

   write(buf, '(ES14.6E2)') v
   s = trim(adjustl(buf))
   endfunction fmt_r4

   pure function fmt_r8(v) result(s)
   real(R8P), intent(in)         :: v
   character(len=:), allocatable :: s
   character(len=32)             :: buf

   write(buf, '(ES15.7E2)') v
   s = trim(adjustl(buf))
   endfunction fmt_r8

   pure function fmt_tick(v) result(s)
   real(R8P), intent(in)         :: v
   character(len=:), allocatable :: s
   character(len=32)             :: buf

   if (abs(v) < 1.0e-12_R8P) then
      s = '0'
   elseif (abs(v) >= 1.0e-2_R8P .and. abs(v) < 1.0e4_R8P) then
      write(buf, '(F12.3)') v
      s = trim(adjustl(buf))
      do while (len(s) > 1 .and. s(len(s):len(s)) == '0')
         s = s(1:len(s) - 1)
      enddo
      if (s(len(s):len(s)) == '.') s = s(1:len(s) - 1)
   else
      write(buf, '(ES10.2E2)') v
      s = trim(adjustl(buf))
   endif
   endfunction fmt_tick

   pure function fmt_vec3_r4(v) result(s)
   real(R4P), intent(in)         :: v(3)
   character(len=:), allocatable :: s

   s = '[' // fmt_r4(v(1)) // ',' // fmt_r4(v(2)) // ',' // fmt_r4(v(3)) // ']'
   endfunction fmt_vec3_r4

   pure function fmt_vec3_r8(v) result(s)
   real(R8P), intent(in)         :: v(3)
   character(len=:), allocatable :: s

   s = '[' // fmt_r8(v(1)) // ',' // fmt_r8(v(2)) // ',' // fmt_r8(v(3)) // ']'
   endfunction fmt_vec3_r8

   pure function itoa(v) result(s)
   integer(I4P), intent(in)      :: v
   character(len=:), allocatable :: s
   character(len=24)             :: buf

   write(buf, '(I0)') v
   s = trim(adjustl(buf))
   endfunction itoa

   pure function html_escape(src) result(out)
   character(len=*), intent(in)  :: src
   character(len=:), allocatable :: out
   integer(I4P)                  :: i
   character(len=1)              :: c

   out = ''
   do i = 1_I4P, len(src, kind=I4P)
      c = src(i:i)
      select case (c)
      case ('&') ; out = out // '&amp;'
      case ('<') ; out = out // '&lt;'
      case ('>') ; out = out // '&gt;'
      case ('"') ; out = out // '&quot;'
      case default ; out = out // c
      endselect
   enddo
   endfunction html_escape

   pure function json_escape(src) result(out)
   character(len=*), intent(in)  :: src
   character(len=:), allocatable :: out
   integer(I4P)                  :: i
   character(len=1)              :: c

   out = ''
   do i = 1_I4P, len(src, kind=I4P)
      c = src(i:i)
      select case (c)
      case ('"') ; out = out // '\"'
      case ('\') ; out = out // '\\'
      case default ; out = out // c
      endselect
   enddo
   endfunction json_escape

endmodule foresight_render3d_html
