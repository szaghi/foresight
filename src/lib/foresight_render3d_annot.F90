!< foresight_render3d_annot, 3D scene annotations: bounding-box axes + ticks, XYZ triad gizmo, and physical scale bar.
module foresight_render3d_annot
!< foresight_render3d_annot, 3D scene annotations: bounding-box axes + ticks, XYZ triad gizmo, and physical scale bar.
!<
!< Composites crisp vector-quality overlays directly onto `scene3d_object`'s rendered `rgba(4, w, h)` framebuffer using
!< `backend_png`'s anti-aliased SDF capsule strokes, 4x4 SSAA polygons, and compiled-in vector font/TeX-math outlines
!< (`foresight_fontdata` / `foresight_mathfont`), with automatic tick placement from `foresight_ticks`:
!< - `axes_box3d_object`: 12-edge 3D bounding-box wireframe with back-edge dimming, automatic silhouette axis selection,
!<   nice major ticks (`linear_ticks`), outward tick marks, and axis titles (`xlabel`, `ylabel`, `zlabel`).
!< - `triad3d_object`: painter-sorted corner XYZ orientation triad with red/green/blue shafts, 4x4 SSAA arrowheads, and
!<   bold labels.
!< - `scalebar3d_object`: physical-length scale bar calibrated at the camera focal plane (perspective or orthographic)
!<   with automatic nice rounding (`1, 2, 5 x 10^k`), end-caps, translucent backing pill, and unit label.
use foresight_backend_png, only : backend_png
use foresight_format, only : gnuplot_real
use foresight_ticks, only : linear_ticks, tick_object
use penf, only : I4P, R4P, R8P

implicit none
private
public :: axes_box3d_object
public :: draw_scene3d_annotations
public :: scalebar3d_object
public :: triad3d_object

real(R8P), parameter :: PI_R8 = acos(-1.0_R8P)

type :: axes_box3d_object
   !< 3D bounding-box wireframe axes with automatic ticks and labels.
   logical           :: active      = .false.   !< Draw 3D bounding-box axes if `.true.`.
   logical           :: auto_bounds = .true.    !< Compute bounds from scene geometry if `.true.`.
   real(R8P)         :: bmin(3)     = 0.0_R8P   !< Explicit lower corner `(xmin, ymin, zmin)`.
   real(R8P)         :: bmax(3)     = 1.0_R8P   !< Explicit upper corner `(xmax, ymax, zmax)`.
   character(len=48) :: xlabel      = 'x'       !< X-axis label.
   character(len=48) :: ylabel      = 'y'       !< Y-axis label.
   character(len=48) :: zlabel      = 'z'       !< Z-axis label.
   character(len=24) :: color       = ''        !< Ink color (empty = auto contrast vs background).
   real(R8P)         :: font_size   = 13.0_R8P  !< Tick & label font size [px].
   real(R8P)         :: line_width  = 1.25_R8P  !< Wireframe stroke width [px].
   logical           :: ticks       = .true.    !< Draw automatic tick marks and numeric labels.
endtype axes_box3d_object

type :: triad3d_object
   !< Corner XYZ orientation triad gizmo.
   logical           :: active    = .false.        !< Draw orientation triad if `.true.`.
   character(len=16) :: corner    = 'bottom-left'  !< `'bottom-left'`, `'bottom-right'`, `'top-left'`, `'top-right'`.
   real(R8P)         :: size_px   = 44.0_R8P       !< Axis arrow length [px].
   character(len=16) :: labels(3) = ['X', 'Y', 'Z'] !< Axis labels.
   character(len=24) :: colors(3) = ['#d62728', '#2ca02c', '#1f77b4'] !< X, Y, Z colors.
endtype triad3d_object

type :: scalebar3d_object
   !< Physical-length scale bar calibrated at the camera focal plane.
   logical           :: active    = .false.        !< Draw scale bar if `.true.`.
   character(len=16) :: corner    = 'bottom-right' !< `'bottom-right'`, `'bottom-left'`, `'top-right'`, `'top-left'`.
   real(R8P)         :: length    = 0.0_R8P        !< Physical length in world units (`<= 0`: auto nice length).
   character(len=32) :: unit      = ''             !< Physical unit suffix (e.g. `'m'`, `'mm'`, `'D'`).
   character(len=24) :: color     = ''             !< Ink color (empty = auto contrast vs background).
   real(R8P)         :: font_size = 13.0_R8P       !< Label font size [px].
endtype scalebar3d_object

contains
   subroutine draw_scene3d_annotations(rgba, w, h, cam_pos, cam_focal, cam_right, cam_up, cam_fwd, fov_deg, ortho, &
                                       eff_ortho, eff_near, bg_rgb, scene_bmin, scene_bmax, axes_box, triad, scalebar)
   !< Composite enabled 3D annotations (bounding-box axes, triad gizmo, scale bar) onto `rgba(4, w, h)`.
   integer(I4P), allocatable, intent(inout) :: rgba(:,:,:)      !< Framebuffer `(4, w, h)` (`0..255`).
   integer(I4P),              intent(in)    :: w, h             !< Framebuffer dimensions [px].
   real(R8P),                 intent(in)    :: cam_pos(3)       !< Camera position.
   real(R8P),                 intent(in)    :: cam_focal(3)     !< Camera focal point.
   real(R8P),                 intent(in)    :: cam_right(3)     !< Camera right basis vector.
   real(R8P),                 intent(in)    :: cam_up(3)        !< Camera up basis vector.
   real(R8P),                 intent(in)    :: cam_fwd(3)       !< Camera forward basis vector.
   real(R8P),                 intent(in)    :: fov_deg          !< Vertical FOV [deg].
   logical,                   intent(in)    :: ortho            !< Orthographic projection flag.
   real(R8P),                 intent(in)    :: eff_ortho        !< Effective orthographic half-height.
   real(R8P),                 intent(in)    :: eff_near         !< Effective near clip plane.
   real(R4P),                 intent(in)    :: bg_rgb(3)        !< Background RGB (`0..1`) for contrast choice.
   real(R8P),                 intent(in)    :: scene_bmin(3)    !< Scene geometry AABB minimum.
   real(R8P),                 intent(in)    :: scene_bmax(3)    !< Scene geometry AABB maximum.
   type(axes_box3d_object),   intent(in)    :: axes_box         !< Bounding-box axes settings.
   type(triad3d_object),      intent(in)    :: triad            !< Orientation triad settings.
   type(scalebar3d_object),   intent(in)    :: scalebar         !< Physical scale bar settings.
   type(backend_png)                        :: dev              !< Pure-Fortran AA line/glyph rasterizer.
   logical                                  :: dark_bg          !< True when background luminance < 0.45.
   character(len=24)                        :: fg_def, dim_col, pill_bg, pill_bd !< Auto-contrasted palette.

   if (.not. (axes_box%active .or. triad%active .or. scalebar%active)) return
   if (.not. allocated(rgba)) return
   if (w < 4_I4P .or. h < 4_I4P) return

   dark_bg = (0.299_R4P * bg_rgb(1) + 0.587_R4P * bg_rgb(2) + 0.114_R4P * bg_rgb(3)) < 0.45_R4P
   if (dark_bg) then
      fg_def  = '#e8edf2'
      dim_col = '#64748b'
      pill_bg = '#0f172a'
      pill_bd = '#475569'
   else
      fg_def  = '#1e293b'
      dim_col = '#94a3b8'
      pill_bg = '#ffffff'
      pill_bd = '#cbd5e1'
   endif

   dev%width = w
   dev%height = h
   dev%clip = [1_I4P, 1_I4P, w, h]
   dev%text_size = 13.0_R8P
   dev%in_area = .false.
   call move_alloc(rgba, dev%fb)

   if (axes_box%active) then
      call draw_axes_box3d(dev, w, h, cam_pos, cam_right, cam_up, cam_fwd, fov_deg, ortho, eff_ortho, eff_near, &
                           scene_bmin, scene_bmax, axes_box, fg_def, dim_col)
   endif
   if (triad%active) then
      call draw_triad3d(dev, w, h, cam_right, cam_up, cam_fwd, triad, fg_def, pill_bg, pill_bd)
   endif
   if (scalebar%active) then
      call draw_scalebar3d(dev, w, h, cam_pos, cam_focal, fov_deg, ortho, eff_ortho, scalebar, fg_def, pill_bg, pill_bd)
   endif

   call move_alloc(dev%fb, rgba)
   endsubroutine draw_scene3d_annotations

   !--- 3D Bounding-Box Axes + Automatic Ticks -------------------------------------------------------------------------

   subroutine draw_axes_box3d(dev, w, h, cam_pos, cam_right, cam_up, cam_fwd, fov_deg, ortho, eff_ortho, eff_near, &
                              scene_bmin, scene_bmax, ax, fg_def, dim_col)
   !< Project and draw a 12-edge 3D bounding box with auto-selected outer silhouette axes, nice ticks, and labels.
   type(backend_png),       intent(inout) :: dev
   integer(I4P),            intent(in)    :: w, h
   real(R8P),               intent(in)    :: cam_pos(3), cam_right(3), cam_up(3), cam_fwd(3)
   real(R8P),               intent(in)    :: fov_deg, eff_ortho, eff_near
   logical,                 intent(in)    :: ortho
   real(R8P),               intent(in)    :: scene_bmin(3), scene_bmax(3)
   type(axes_box3d_object), intent(in)    :: ax
   character(len=*),        intent(in)    :: fg_def, dim_col
   integer(I4P), parameter :: EDGES(2, 12) = reshape([ &
      1,2, 3,4, 5,6, 7,8, &  ! 4 X edges
      1,3, 2,4, 5,7, 6,8, &  ! 4 Y edges
      1,5, 2,6, 3,7, 4,8 ], [2, 12])
   real(R8P)                 :: bmin(3), bmax(3), c3(3, 8), cx(8), cy(8), cz(8), ctr(2)
   real(R8P)                 :: p0(3), p1(3), q0(2), q1(2), zv, ex(2), ey(2), dx, dy, elen
   real(R8P)                 :: out_dir(2), best_score, score, t_frac, px, py, last_px, last_py
   real(R8P)                 :: lo, hi, tick_len, lbl_off, title_off, tx(2), ty(2), mid(2), deg
   logical                   :: ok(8), is_axis_edge(12), ok_p
   integer(I4P)              :: i, j, e, axis_k, best_e(3), e_start, e_end, nt, k
   integer(I4P)              :: i1, i2, far_c
   character(len=24)         :: ink_col
   character(len=48)         :: ax_lbl(3)
   character(len=6)          :: anch
   type(tick_object), allocatable :: ticks(:)

   if (ax%auto_bounds) then
      bmin = scene_bmin ; bmax = scene_bmax
   else
      bmin = ax%bmin ; bmax = ax%bmax
   endif
   if (any(bmax <= bmin + 1.0e-12_R8P)) return

   ink_col = trim(ax%color)
   if (len_trim(ink_col) == 0) ink_col = trim(fg_def)

   ! Build 8 box corners (bit 0 = X, bit 1 = Y, bit 2 = Z)
   do i = 0_I4P, 7_I4P
      c3(1, i + 1_I4P) = merge(bmax(1), bmin(1), iand(i, 1_I4P) /= 0_I4P)
      c3(2, i + 1_I4P) = merge(bmax(2), bmin(2), iand(i, 2_I4P) /= 0_I4P)
      c3(3, i + 1_I4P) = merge(bmax(3), bmin(3), iand(i, 4_I4P) /= 0_I4P)
      call project_point(c3(:, i + 1_I4P), w, h, cam_pos, cam_right, cam_up, cam_fwd, fov_deg, ortho, eff_ortho, &
                         eff_near, cx(i + 1_I4P), cy(i + 1_I4P), cz(i + 1_I4P), ok(i + 1_I4P))
   enddo
   if (count(ok) < 4_I4P) return

   ! Projected box center (mean of valid corners) & farthest corner
   ctr = 0.0_R8P
   far_c = 1_I4P
   do i = 1_I4P, 8_I4P
      if (ok(i)) ctr = ctr + [cx(i), cy(i)]
      if (cz(i) > cz(far_c)) far_c = i
   enddo
   ctr = ctr / real(count(ok), R8P)

   ! Choose one outer silhouette edge per coordinate axis (X: 1..4, Y: 5..8, Z: 9..12).
   ! Prefer lower-perimeter edges for X/Y (larger screen Y) and outer left/right edge for Z,
   ! avoiding edges touching the farthest corner.
   best_e = 0_I4P
   is_axis_edge = .false.
   do axis_k = 1_I4P, 3_I4P
      e_start = (axis_k - 1_I4P) * 4_I4P + 1_I4P
      e_end   = e_start + 3_I4P
      best_score = -1.0e30_R8P
      do e = e_start, e_end
         i1 = EDGES(1, e) ; i2 = EDGES(2, e)
         if (.not. (ok(i1) .and. ok(i2))) cycle
         elen = hypot(cx(i2) - cx(i1), cy(i2) - cy(i1))
         if (elen < 12.0_R8P) cycle
         mid = 0.5_R8P * [cx(i1) + cx(i2), cy(i1) + cy(i2)]
         if (axis_k <= 2_I4P) then
            ! Prefer bottom-most silhouette edge for X and Y
            score = (mid(2) - ctr(2)) + 0.25_R8P * hypot(mid(1) - ctr(1), mid(2) - ctr(2))
         else
            ! Prefer left-most outer silhouette edge for Z
            score = -(mid(1) - ctr(1)) + 0.35_R8P * hypot(mid(1) - ctr(1), mid(2) - ctr(2))
         endif
         if (i1 == far_c .or. i2 == far_c) score = score - 1.0e4_R8P
         if (score > best_score) then
            best_score = score
            best_e(axis_k) = e
         endif
      enddo
      if (best_e(axis_k) > 0_I4P) is_axis_edge(best_e(axis_k)) = .true.
   enddo

   ! 1. Draw back/interior wireframe edges subtly, then front & axis edges crisply
   do e = 1_I4P, 12_I4P
      i1 = EDGES(1, e) ; i2 = EDGES(2, e)
      if (.not. (ok(i1) .and. ok(i2))) cycle
      ex = [cx(i1), cx(i2)] ; ey = [cy(i1), cy(i2)]
      if (is_axis_edge(e)) then
         call dev%polyline(ex, ey, trim(ink_col), max(ax%line_width, 1.25_R8P), '')
      elseif (i1 == far_c .or. i2 == far_c) then
         call dev%polyline(ex, ey, trim(dim_col), max(0.75_R8P * ax%line_width, 0.7_R8P), '4,4')
      else
         call dev%polyline(ex, ey, trim(dim_col), max(0.90_R8P * ax%line_width, 0.85_R8P), '')
      endif
   enddo

   ! 2. Draw ticks and axis titles along the 3 chosen outer silhouette edges
   ax_lbl(1) = ax%xlabel ; ax_lbl(2) = ax%ylabel ; ax_lbl(3) = ax%zlabel
   dev%text_size = max(ax%font_size, 8.0_R8P)
   dev%font%size = dev%text_size
   dev%font%bold = .false.
   tick_len = 6.0_R8P

   do axis_k = 1_I4P, 3_I4P
      e = best_e(axis_k)
      if (e <= 0_I4P) cycle
      i1 = EDGES(1, e) ; i2 = EDGES(2, e)
      p0 = c3(:, i1) ; p1 = c3(:, i2)
      q0 = [cx(i1), cy(i1)] ; q1 = [cx(i2), cy(i2)]
      dx = q1(1) - q0(1) ; dy = q1(2) - q0(2)
      elen = hypot(dx, dy)
      if (elen < 16.0_R8P) cycle

      ! Unit normal pointing outward from projected box center
      out_dir = [-dy / elen, dx / elen]
      mid = 0.5_R8P * (q0 + q1)
      if (dot_product(out_dir, mid - ctr) < 0.0_R8P) out_dir = -out_dir

      if (abs(out_dir(1)) > 0.45_R8P) then
         anch = merge('start ', 'end   ', out_dir(1) > 0.0_R8P)
      else
         anch = 'middle'
      endif

      if (ax%ticks) then
         lo = bmin(axis_k) ; hi = bmax(axis_k)
         call linear_ticks(lo, hi, elen, .false., .false., ticks)
         nt = 0_I4P
         if (allocated(ticks)) nt = size(ticks, kind=I4P)
         last_px = -1.0e9_R8P ; last_py = -1.0e9_R8P
         do k = 1_I4P, nt
            if (.not. ticks(k)%major) cycle
            if (ticks(k)%value < bmin(axis_k) - 1.0e-9_R8P * (bmax(axis_k) - bmin(axis_k))) cycle
            if (ticks(k)%value > bmax(axis_k) + 1.0e-9_R8P * (bmax(axis_k) - bmin(axis_k))) cycle
            t_frac = (ticks(k)%value - bmin(axis_k)) / max(bmax(axis_k) - bmin(axis_k), 1.0e-30_R8P)
            call project_point(p0 + t_frac * (p1 - p0), w, h, cam_pos, cam_right, cam_up, cam_fwd, fov_deg, ortho, &
                               eff_ortho, eff_near, px, py, zv, ok_p)
            if (.not. ok_p) cycle
            if (px < 4.0_R8P .or. px > real(w - 4_I4P, R8P) .or. py < 4.0_R8P .or. py > real(h - 4_I4P, R8P)) cycle
            ! Draw tick mark
            tx = [px, px + tick_len * out_dir(1)]
            ty = [py, py + tick_len * out_dir(2)]
            call dev%polyline(tx, ty, trim(ink_col), max(ax%line_width, 1.1_R8P), '')
            ! Skip colliding labels
            if (hypot(px - last_px, py - last_py) < 2.2_R8P * dev%text_size) cycle
            last_px = px ; last_py = py
            lbl_off = tick_len + 4.0_R8P + merge(0.75_R8P * dev%text_size, 0.25_R8P * dev%text_size, out_dir(2) > 0.3_R8P)
            call dev%text(px + lbl_off * out_dir(1), py + lbl_off * out_dir(2) + 0.30_R8P * dev%text_size, &
                          trim(ticks(k)%label), trim(anch), color=trim(ink_col))
         enddo
         if (allocated(ticks)) deallocate(ticks)
      endif

      ! Axis title centered outside tick row
      if (len_trim(ax_lbl(axis_k)) > 0) then
         dev%font%bold = .true.
         title_off = tick_len + merge(2.4_R8P * dev%text_size, 1.2_R8P * dev%text_size, ax%ticks)
         if (abs(out_dir(1)) > 0.5_R8P .and. ax%ticks) title_off = title_off + 1.4_R8P * dev%text_size
         deg = 0.0_R8P
         call dev%text(mid(1) + title_off * out_dir(1), mid(2) + title_off * out_dir(2) + 0.32_R8P * dev%text_size, &
                       trim(ax_lbl(axis_k)), trim(anch), rotate=deg, color=trim(ink_col))
         dev%font%bold = .false.
      endif
   enddo
   endsubroutine draw_axes_box3d

   !--- Corner XYZ Orientation Triad Gizmo -----------------------------------------------------------------------------

   subroutine draw_triad3d(dev, w, h, cam_right, cam_up, cam_fwd, tr, fg_def, pill_bg, pill_bd)
   !< Draw a painter-sorted corner XYZ orientation triad with AA shafts, 4x4 SSAA arrowheads, and bold labels.
   type(backend_png),    intent(inout) :: dev
   integer(I4P),         intent(in)    :: w, h
   real(R8P),            intent(in)    :: cam_right(3), cam_up(3), cam_fwd(3)
   type(triad3d_object), intent(in)    :: tr
   character(len=*),     intent(in)    :: fg_def, pill_bg, pill_bd
   real(R8P), parameter :: UNIT_V(3, 3) = reshape([1.0_R8P, 0.0_R8P, 0.0_R8P, &
                                                   0.0_R8P, 1.0_R8P, 0.0_R8P, &
                                                   0.0_R8P, 0.0_R8P, 1.0_R8P], [3, 3])
   real(R8P) :: sz, pad, cx, cy, sx(3), sy(3), depth(3), dx, dy, alen, ux, uy, nx, ny
   real(R8P) :: head_len, head_w, tip_x, tip_y, base_x, base_y, ax(3), ay(3), lx, ly
   real(R8P) :: disc_x(24), disc_y(24), ang, rad
   integer(I4P) :: ord(3), k, j, tmp_i, a
   character(len=24) :: col

   sz = min(max(tr%size_px, 18.0_R8P), 0.22_R8P * real(min(w, h), R8P))
   pad = sz + 26.0_R8P
   select case (trim(adjustl(tr%corner)))
   case ('bottom-right')
      cx = real(w, R8P) - pad ; cy = real(h, R8P) - pad
   case ('top-left')
      cx = pad ; cy = pad
   case ('top-right')
      cx = real(w, R8P) - pad ; cy = pad
   case default ! 'bottom-left'
      cx = pad ; cy = real(h, R8P) - pad
   endselect

   ! Subtle translucent circular backing medallion
   rad = sz + 18.0_R8P
   do j = 1_I4P, 24_I4P
      ang = 2.0_R8P * PI_R8 * real(j - 1_I4P, R8P) / 24.0_R8P
      disc_x(j) = cx + rad * cos(ang)
      disc_y(j) = cy + rad * sin(ang)
   enddo
   call dev%polygon(disc_x, disc_y, trim(pill_bg), 0.72_R8P, trim(pill_bd), 1.0_R8P)

   ! Project world X, Y, Z unit vectors into screen space (y downward)
   do k = 1_I4P, 3_I4P
      sx(k) =  dot_product(UNIT_V(:, k), cam_right) * sz
      sy(k) = -dot_product(UNIT_V(:, k), cam_up)    * sz
      depth(k) = dot_product(UNIT_V(:, k), cam_fwd)
      ord(k) = k
   enddo

   ! Painter's order: draw farthest (largest depth) first, closest last
   do k = 1_I4P, 2_I4P
      do j = k + 1_I4P, 3_I4P
         if (depth(ord(j)) > depth(ord(k))) then
            tmp_i = ord(k) ; ord(k) = ord(j) ; ord(j) = tmp_i
         endif
      enddo
   enddo

   dev%text_size = max(11.0_R8P, min(15.0_R8P, 0.28_R8P * sz))
   dev%font%size = dev%text_size
   dev%font%bold = .true.

   ! Draw center hub dot
   call dev%dots([cx], [cy], trim(fg_def), 5.0_R8P)

   head_len = max(7.0_R8P, 0.24_R8P * sz)
   head_w   = max(3.5_R8P, 0.11_R8P * sz)
   do j = 1_I4P, 3_I4P
      a = ord(j)
      col = trim(tr%colors(a))
      if (len_trim(col) == 0) col = trim(fg_def)
      dx = sx(a) ; dy = sy(a)
      alen = hypot(dx, dy)
      tip_x = cx + dx ; tip_y = cy + dy
      if (alen > 2.5_R8P) then
         ux = dx / alen ; uy = dy / alen
         nx = -uy ; ny = ux
         base_x = tip_x - min(head_len, 0.55_R8P * alen) * ux
         base_y = tip_y - min(head_len, 0.55_R8P * alen) * uy
         call dev%polyline([cx, base_x], [cy, base_y], trim(col), 2.5_R8P, '')
         ax = [tip_x, base_x + head_w * nx, base_x - head_w * nx]
         ay = [tip_y, base_y + head_w * ny, base_y - head_w * ny]
         call dev%polygon(ax, ay, trim(col), 1.0_R8P, 'none', 0.0_R8P)
         lx = tip_x + 9.5_R8P * ux
         ly = tip_y + 9.5_R8P * uy + 0.34_R8P * dev%text_size
      else
         call dev%dots([cx], [cy], trim(col), 6.0_R8P)
         lx = cx + 10.0_R8P
         ly = cy + 0.34_R8P * dev%text_size
      endif
      if (len_trim(tr%labels(a)) > 0) then
         call dev%text(lx, ly, trim(tr%labels(a)), 'middle', color=trim(col))
      endif
   enddo
   dev%font%bold = .false.
   endsubroutine draw_triad3d

   !--- Physical Scale Bar Calibrated at Focal Plane -------------------------------------------------------------------

   subroutine draw_scalebar3d(dev, w, h, cam_pos, cam_focal, fov_deg, ortho, eff_ortho, sb, fg_def, pill_bg, pill_bd)
   !< Draw a physical-length scale bar calibrated at the focal plane (perspective or orthographic).
   type(backend_png),       intent(inout) :: dev
   integer(I4P),            intent(in)    :: w, h
   real(R8P),               intent(in)    :: cam_pos(3), cam_focal(3), fov_deg, eff_ortho
   logical,                 intent(in)    :: ortho
   type(scalebar3d_object), intent(in)    :: sb
   character(len=*),        intent(in)    :: fg_def, pill_bg, pill_bd
   real(R8P) :: dist, fov_rad, px_per_unit, phys_len, bar_px, x0, x1, y_bar, pad_x, pad_y, cap_h
   real(R8P) :: pill_x(4), pill_y(4), px_l, px_r, py_t, py_b
   character(len=24) :: ink_col
   character(len=:), allocatable :: lbl

   if (ortho) then
      px_per_unit = real(h, R8P) / max(2.0_R8P * eff_ortho, 1.0e-30_R8P)
   else
      dist = sqrt(sum((cam_focal - cam_pos)**2))
      fov_rad = min(max(fov_deg, 1.0_R8P), 170.0_R8P) * PI_R8 / 180.0_R8P
      px_per_unit = real(h, R8P) / max(2.0_R8P * max(dist, 1.0e-12_R8P) * tan(0.5_R8P * fov_rad), 1.0e-30_R8P)
   endif
   if (px_per_unit <= 1.0e-30_R8P) return

   if (sb%length > 0.0_R8P) then
      phys_len = sb%length
   else
      phys_len = nice_round_length(0.15_R8P * real(w, R8P) / px_per_unit)
   endif
   bar_px = phys_len * px_per_unit
   if (bar_px < 12.0_R8P .or. bar_px > 0.80_R8P * real(w, R8P)) return

   ink_col = trim(sb%color)
   if (len_trim(ink_col) == 0) ink_col = trim(fg_def)

   dev%text_size = max(sb%font_size, 9.0_R8P)
   dev%font%size = dev%text_size
   dev%font%bold = .true.

   if (len_trim(sb%unit) > 0) then
      lbl = trim(gnuplot_real(phys_len))//' '//trim(sb%unit)
   else
      lbl = trim(gnuplot_real(phys_len))
   endif

   pad_x = 24.0_R8P
   pad_y = 22.0_R8P
   cap_h = 5.0_R8P
   select case (trim(adjustl(sb%corner)))
   case ('bottom-left')
      x0 = pad_x ; x1 = x0 + bar_px ; y_bar = real(h, R8P) - pad_y
   case ('top-left')
      x0 = pad_x ; x1 = x0 + bar_px ; y_bar = pad_y + dev%text_size + 10.0_R8P
   case ('top-right')
      x1 = real(w, R8P) - pad_x ; x0 = x1 - bar_px ; y_bar = pad_y + dev%text_size + 10.0_R8P
   case default ! 'bottom-right'
      x1 = real(w, R8P) - pad_x ; x0 = x1 - bar_px ; y_bar = real(h, R8P) - pad_y
   endselect

   ! Translucent backing pill
   px_l = x0 - 12.0_R8P
   px_r = x1 + 12.0_R8P
   py_t = y_bar - dev%text_size - 13.0_R8P
   py_b = y_bar + cap_h + 7.0_R8P
   pill_x = [px_l, px_r, px_r, px_l]
   pill_y = [py_t, py_t, py_b, py_b]
   call dev%polygon(pill_x, pill_y, trim(pill_bg), 0.78_R8P, trim(pill_bd), 1.0_R8P)

   ! Main bar + end-caps + midpoint tick
   call dev%polyline([x0, x1], [y_bar, y_bar], trim(ink_col), 2.5_R8P, '')
   call dev%polyline([x0, x0], [y_bar - cap_h, y_bar + cap_h], trim(ink_col), 2.0_R8P, '')
   call dev%polyline([x1, x1], [y_bar - cap_h, y_bar + cap_h], trim(ink_col), 2.0_R8P, '')
   call dev%polyline([0.5_R8P * (x0 + x1), 0.5_R8P * (x0 + x1)], [y_bar - 0.6_R8P * cap_h, y_bar], trim(ink_col), 1.4_R8P, '')

   ! Centered physical length label above the bar
   call dev%text(0.5_R8P * (x0 + x1), y_bar - cap_h - 4.0_R8P, trim(lbl), 'middle', color=trim(ink_col))
   dev%font%bold = .false.
   endsubroutine draw_scalebar3d

   !--- Projection & Rounding Helpers ----------------------------------------------------------------------------------

   pure subroutine project_point(p, w, h, cam_pos, cam_right, cam_up, cam_fwd, fov_deg, ortho, eff_ortho, eff_near, &
                                 sx, sy, zv, ok)
   !< Project a world 3D point `p` to screen pixel coordinates `(sx, sy)` (y downward, matching `render_opaque`).
   real(R8P),    intent(in)  :: p(3), cam_pos(3), cam_right(3), cam_up(3), cam_fwd(3)
   integer(I4P), intent(in)  :: w, h
   real(R8P),    intent(in)  :: fov_deg, eff_ortho, eff_near
   logical,      intent(in)  :: ortho
   real(R8P),    intent(out) :: sx, sy, zv
   logical,      intent(out) :: ok
   real(R8P)                 :: d(3), vx, vy, fov_rad, half_h, aspect, half_w, nx, ny

   d = p - cam_pos
   vx = dot_product(d, cam_right)
   vy = dot_product(d, cam_up)
   zv = dot_product(d, cam_fwd)
   if (.not. ortho .and. zv <= eff_near) then
      sx = 0.0_R8P ; sy = 0.0_R8P ; ok = .false. ; return
   endif
   aspect = real(w, R8P) / real(max(h, 1_I4P), R8P)
   if (ortho) then
      half_h = max(eff_ortho, 1.0e-12_R8P)
      half_w = half_h * aspect
      nx = vx / half_w
      ny = vy / half_h
   else
      fov_rad = min(max(fov_deg, 1.0_R8P), 170.0_R8P) * PI_R8 / 180.0_R8P
      half_h = tan(0.5_R8P * fov_rad)
      half_w = half_h * aspect
      nx = vx / (zv * half_w)
      ny = vy / (zv * half_h)
   endif
   sx = 0.5_R8P * (nx + 1.0_R8P) * real(w, R8P)
   sy = 0.5_R8P * (1.0_R8P - ny) * real(h, R8P)
   ok = .true.
   endsubroutine project_point

   pure function nice_round_length(target) result(val)
   !< Snap positive `target` to the nearest `{1, 2, 5} x 10^k` value.
   real(R8P), intent(in) :: target
   real(R8P)             :: val, dec, frac

   if (target <= 0.0_R8P) then
      val = 1.0_R8P ; return
   endif
   dec = 10.0_R8P ** floor(log10(target))
   frac = target / dec
   if (frac < 1.5_R8P) then
      val = 1.0_R8P * dec
   elseif (frac < 3.5_R8P) then
      val = 2.0_R8P * dec
   elseif (frac < 7.5_R8P) then
      val = 5.0_R8P * dec
   else
      val = 10.0_R8P * dec
   endif
   endfunction nice_round_length
endmodule foresight_render3d_annot
