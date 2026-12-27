!< foresight_backend_png, standalone pure-Fortran PNG raster framebuffer device.
module foresight_backend_png
!< foresight_backend_png, standalone pure-Fortran PNG raster framebuffer device.
!<
!< Implements `backend_object` directly onto an in-memory RGBA framebuffer encoded by `foresight_png` + `foresight_deflate`
!< (zero external C/PNG/Cairo/FreeType dependencies):
!< - Anti-aliased SDF capsule strokes for solid and dashed polylines, ticks, borders, error bars, and arrowheads.
!< - 4x4 supersampled non-zero-winding scanline rasterizer for filled polygons and compiled-in vector font/TeX-math glyph
!<   outlines (`foresight_textlayout`, `foresight_fontdata`, `foresight_mathfont`).
!< - Nearest-neighbor and bilinear image / pixmap blitting with Porter-Duff source-over alpha compositing.
!< - All rasterized geometry coordinates are quantized to 1/16-pixel sub-pixel steps before scanline/SDF coverage so
!<   PNG bytes are 100% deterministic and byte-identical across gfortran, nvfortran, and ifx.
use foresight_backend, only : arrow_head, backend_object, sized_head
use foresight_enhanced, only : has_markup, markup_width
use foresight_font, only : face_of, font_object, text_advance
use foresight_fontdata, only : face_upm, glyph_outline
use foresight_math, only : MATH_FACE
use foresight_mathfont, only : MATH_UPM, math_outline
use foresight_palette, only : named_color
use foresight_png, only : png_write
use foresight_textlayout, only : has_math, layout_text, math_text_width, placed_glyph
use penf, only : I4P, R8P

implicit none
private
public :: backend_png

real(R8P),    parameter :: PI          = acos(-1.0_R8P) !< Pi.
integer(I4P), parameter :: SSAA        = 4_I4P          !< 4x4 supersampling for scanline fills & glyphs.
real(R8P),    parameter :: QUANT_SCALE = 16.0_R8P       !< 1/16-px coordinate quantization for cross-compiler identity.

type, extends(backend_object) :: backend_png
   !< Standalone pure-Fortran PNG raster backend.
   integer(I4P)                  :: effort = 2_I4P       !< Deflate effort (passed to `png_write`).
   integer(I4P)                  :: width = 0_I4P        !< Framebuffer width [px].
   integer(I4P)                  :: height = 0_I4P       !< Framebuffer height [px].
   real(R8P)                     :: area(4) = 0.0_R8P    !< Active plot area [x, y, w, h] [px].
   integer(I4P)                  :: clip(4) = 0_I4P      !< Active integer clip box [x0, y0, x1, y1] (1-based).
   logical                       :: in_area = .false.    !< Inside `begin_plot_area` .. `end_plot_area`.
   character(len=:), allocatable :: file                 !< Output PNG path.
   integer(I4P),     allocatable :: fb(:,:,:)            !< RGBA framebuffer `(4, width, height)`, 0..255.
   contains
      procedure, pass(self) :: begin_page      !< Allocate framebuffer.
      procedure, pass(self) :: end_page        !< Encode and atomically write PNG.
      procedure, pass(self) :: rect            !< Filled/stroked rectangle [px].
      procedure, pass(self) :: polyline        !< Solid/dashed AA polyline [px].
      procedure, pass(self) :: dots            !< Round dots / gnuplot markers [px].
      procedure, pass(self) :: polygon         !< 4x4 SSAA filled polygon [px].
      procedure, pass(self) :: image           !< Raster image blit [px].
      procedure, pass(self) :: text            !< Compiled-in glyph & TeX-math text [px].
      procedure, pass(self) :: begin_plot_area !< Set plot-area clip box.
      procedure, pass(self) :: end_plot_area   !< Restore full-page clip box.
      procedure, pass(self) :: data_polyline   !< Polyline in unit square.
      procedure, pass(self) :: data_dots       !< Dots/markers in unit square.
      procedure, pass(self) :: data_bars       !< Error bars in unit square.
      procedure, pass(self) :: data_polygon    !< Polygon in unit square.
      procedure, pass(self) :: data_image      !< Raster image in unit square.
      procedure, pass(self) :: data_arrows     !< Arrows in unit square.
      procedure, pass(self) :: data_label      !< Label in unit square.
      procedure, pass(self) :: text_width      !< Text width [px].
      procedure, pass(self) :: rotates_text    !< Supports rotated labels (.true.).
endtype backend_png

contains
   !--- Page & clip lifecycle ------------------------------------------------------------------------------------------

   subroutine begin_page(self, file, width, height, font_size)
   !< Allocate the RGBA framebuffer for `width x height` pixels and clear to the theme background.
   class(backend_png), intent(inout) :: self      !< Device.
   character(len=*),   intent(in)    :: file      !< Output PNG path.
   real(R8P),          intent(in)    :: width     !< Page width [px].
   real(R8P),          intent(in)    :: height    !< Page height [px].
   real(R8P),          intent(in)    :: font_size !< Default font size [px].
   integer(I4P)                      :: rgba(4)   !< Background color.
   logical                           :: visible   !< Background visible.

   self%file = file
   self%width = max(1_I4P, nint(width, I4P))
   self%height = max(1_I4P, nint(height, I4P))
   self%text_size = font_size
   self%in_area = .false.
   self%clip = [1_I4P, 1_I4P, self%width, self%height]
   if (allocated(self%fb)) deallocate(self%fb)
   allocate(self%fb(4, self%width, self%height))
   call parse_color(self%theme%background, 1.0_R8P, rgba, visible)
   if (.not. visible) rgba = [255_I4P, 255_I4P, 255_I4P, 255_I4P]
   self%fb(1, :, :) = rgba(1)
   self%fb(2, :, :) = rgba(2)
   self%fb(3, :, :) = rgba(3)
   self%fb(4, :, :) = rgba(4)
   endsubroutine begin_page

   subroutine end_page(self)
   !< Encode the RGBA framebuffer and atomically write the PNG file.
   class(backend_png), intent(inout) :: self !< Device.
   integer(I4P)                      :: ios  !< Status.
   character(len=:), allocatable     :: msg  !< Error message.

   if (self%iostat /= 0_I4P .or. .not. allocated(self%fb)) return
   call png_write(self%file, self%fb, self%effort, ios, msg)
   if (ios /= 0_I4P) call self%failed(ios, msg)
   deallocate(self%fb)
   endsubroutine end_page

   subroutine begin_plot_area(self, x, y, width, height)
   !< Record the plot area transform and clamp active pixel clipping to it.
   class(backend_png), intent(inout) :: self   !< Device.
   real(R8P),          intent(in)    :: x, y, width, height !< Plot area [px].

   self%area = [x, y, width, height]
   self%in_area = .true.
   self%clip(1) = max(1_I4P, int(floor(x), I4P) + 1_I4P)
   self%clip(2) = max(1_I4P, int(floor(y), I4P) + 1_I4P)
   self%clip(3) = min(self%width,  int(ceiling(x + width), I4P))
   self%clip(4) = min(self%height, int(ceiling(y + height), I4P))
   endsubroutine begin_plot_area

   subroutine end_plot_area(self)
   !< Restore full-page clipping.
   class(backend_png), intent(inout) :: self !< Device.

   self%in_area = .false.
   self%clip = [1_I4P, 1_I4P, self%width, self%height]
   endsubroutine end_plot_area

   !--- Page primitives ------------------------------------------------------------------------------------------------

   subroutine rect(self, x, y, width, height, stroke, fill, line_width)
   !< Crisp filled rectangle with optional border stroke.
   class(backend_png), intent(inout) :: self       !< Device.
   real(R8P),          intent(in)    :: x, y, width, height !< Box [px].
   character(len=*),   intent(in)    :: stroke, fill        !< Colors.
   real(R8P),          intent(in)    :: line_width          !< Border width [px].
   integer(I4P)                      :: rgba(4), x0, y0, x1, y1, ix, iy !< Fill bounds.
   logical                           :: vis        !< Visible.
   real(R8P)                         :: rx(5), ry(5) !< Border outline.

   if (.not. allocated(self%fb)) return
   call parse_color(self%theme%map(fill), 1.0_R8P, rgba, vis)
   if (vis .and. width > 0.0_R8P .and. height > 0.0_R8P) then
      x0 = max(self%clip(1), int(floor(q16(x)), I4P) + 1_I4P)
      y0 = max(self%clip(2), int(floor(q16(y)), I4P) + 1_I4P)
      x1 = min(self%clip(3), int(ceiling(q16(x + width)), I4P))
      y1 = min(self%clip(4), int(ceiling(q16(y + height)), I4P))
      do iy = y0, y1
         do ix = x0, x1
            call blend_pixel(self%fb, ix, iy, rgba, 1.0_R8P)
         enddo
      enddo
   endif
   if (trim(stroke) /= 'none' .and. line_width > 0.0_R8P) then
      rx = [x, x + width, x + width, x, x]
      ry = [y, y, y + height, y + height, y]
      call self%polyline(rx, ry, stroke, line_width, '')
   endif
   endsubroutine rect

   subroutine polyline(self, x, y, color, line_width, dasharray)
   !< Anti-aliased solid or dashed polyline [px].
   class(backend_png), intent(inout) :: self       !< Device.
   real(R8P),          intent(in)    :: x(:), y(:) !< Vertices [px].
   character(len=*),   intent(in)    :: color      !< Stroke color.
   real(R8P),          intent(in)    :: line_width !< Width [px].
   character(len=*),   intent(in)    :: dasharray  !< SVG dash pattern (empty = solid).
   integer(I4P)                      :: rgba(4), n, k, ndash, didx !< Counters.
   real(R8P)                         :: dashes(16), phase, seg_len, rem, adv, t0, t1, x0, y0, x1, y1, lw !< Dash state.
   logical                           :: vis, drawing !< Flags.

   if (.not. allocated(self%fb)) return
   n = min(size(x, kind=I4P), size(y, kind=I4P))
   if (n < 2_I4P .or. line_width <= 0.0_R8P) return
   call parse_color(self%theme%map(color), 1.0_R8P, rgba, vis)
   if (.not. vis) return
   lw = max(line_width, 0.5_R8P)
   call parse_dasharray(dasharray, dashes, ndash)

   if (ndash == 0_I4P) then
      do k = 1_I4P, n - 1_I4P
         call draw_segment_aa(self%fb, self%clip, q16(x(k)), q16(y(k)), q16(x(k + 1_I4P)), q16(y(k + 1_I4P)), lw, rgba)
      enddo
      return
   endif

   didx = 1_I4P
   phase = 0.0_R8P
   drawing = .true.
   do k = 1_I4P, n - 1_I4P
      x0 = q16(x(k)) ; y0 = q16(y(k))
      x1 = q16(x(k + 1_I4P)) ; y1 = q16(y(k + 1_I4P))
      seg_len = hypot(x1 - x0, y1 - y0)
      if (seg_len <= 1.0e-9_R8P) cycle
      t0 = 0.0_R8P
      do while (t0 < seg_len - 1.0e-9_R8P)
         rem = dashes(didx) - phase
         adv = min(rem, seg_len - t0)
         t1 = t0 + adv
         if (drawing .and. adv > 1.0e-6_R8P) then
            call draw_segment_aa(self%fb, self%clip, x0 + (t0 / seg_len) * (x1 - x0), y0 + (t0 / seg_len) * (y1 - y0), &
                                 x0 + (t1 / seg_len) * (x1 - x0), y0 + (t1 / seg_len) * (y1 - y0), lw, rgba)
         endif
         t0 = t1
         phase = phase + adv
         if (phase >= dashes(didx) - 1.0e-9_R8P) then
            phase = 0.0_R8P
            didx = mod(didx, ndash) + 1_I4P
            drawing = .not. drawing
         endif
      enddo
   enddo
   endsubroutine polyline

   subroutine polygon(self, x, y, fill, opacity, stroke, line_width, ghost)
   !< 4x4 supersampled filled polygon with optional stroked border [px].
   class(backend_png), intent(inout)        :: self       !< Device.
   real(R8P),          intent(in)           :: x(:), y(:) !< Vertices [px].
   character(len=*),   intent(in)           :: fill       !< Fill color.
   real(R8P),          intent(in)           :: opacity    !< Opacity in [0, 1].
   character(len=*),   intent(in)           :: stroke     !< Border color.
   real(R8P),          intent(in)           :: line_width !< Border width [px].
   logical,            intent(in), optional :: ghost      !< Unlit segmented cell.
   real(R8P)                                :: op         !< Effective opacity.
   integer(I4P)                             :: rgba(4), n, starts(1), lens(1) !< Geometry.
   real(R8P), allocatable                   :: vx(:), vy(:) !< Quantized vertices.
   logical                                  :: vis, is_ghost !< Flags.

   if (.not. allocated(self%fb)) return
   n = min(size(x, kind=I4P), size(y, kind=I4P))
   if (n < 3_I4P) return
   is_ghost = .false.
   if (present(ghost)) is_ghost = ghost
   op = merge(self%theme%ghost, opacity, is_ghost)
   call parse_color(self%theme%map(fill), op, rgba, vis)
   if (vis) then
      allocate(vx(n), vy(n))
      vx = q16(x(1:n)) ; vy = q16(y(1:n))
      starts(1) = 1_I4P ; lens(1) = n
      call rasterize_contours(self%fb, self%clip, vx, vy, starts, lens, 1_I4P, rgba)
   endif
   if (.not. is_ghost .and. trim(stroke) /= 'none' .and. line_width > 0.0_R8P) then
      call self%polyline([x(1:n), x(1)], [y(1:n), y(1)], stroke, line_width, '')
   endif
   endsubroutine polygon

   subroutine dots(self, x, y, color, diameter, pt, line_width)
   !< Filled round dots or gnuplot point-type markers [px].
   class(backend_png), intent(inout)        :: self       !< Device.
   real(R8P),          intent(in)           :: x(:), y(:) !< Centers [px].
   character(len=*),   intent(in)           :: color      !< Color.
   real(R8P),          intent(in)           :: diameter   !< Diameter / width [px].
   integer(I4P),       intent(in), optional :: pt         !< gnuplot point type.
   real(R8P),          intent(in), optional :: line_width !< Marker stroke width [px].
   integer(I4P)                             :: rgba(4), n, k, ptype !< Counters.
   real(R8P)                                :: r, lw, cx, cy, px(4), py(4) !< Marker geometry.
   logical                                  :: vis        !< Visible.

   if (.not. allocated(self%fb)) return
   n = min(size(x, kind=I4P), size(y, kind=I4P))
   if (n < 1_I4P) return
   call parse_color(self%theme%map(color), 1.0_R8P, rgba, vis)
   if (.not. vis) return
   r = 0.5_R8P * max(diameter, 1.0_R8P)
   lw = 1.0_R8P
   if (present(line_width)) lw = max(line_width, 0.75_R8P)
   ptype = 7_I4P
   if (present(pt)) then
      if (pt <= 0_I4P) then
         ptype = 7_I4P
      else
         ptype = mod(pt - 1_I4P, 15_I4P) + 1_I4P
      endif
   endif
   do k = 1_I4P, n
      cx = q16(x(k)) ; cy = q16(y(k))
      select case (ptype)
      case (1_I4P) ! +
         call draw_segment_aa(self%fb, self%clip, cx - r, cy, cx + r, cy, lw, rgba)
         call draw_segment_aa(self%fb, self%clip, cx, cy - r, cx, cy + r, lw, rgba)
      case (2_I4P) ! x
         call draw_segment_aa(self%fb, self%clip, cx - r*0.75_R8P, cy - r*0.75_R8P, cx + r*0.75_R8P, cy + r*0.75_R8P, lw, rgba)
         call draw_segment_aa(self%fb, self%clip, cx - r*0.75_R8P, cy + r*0.75_R8P, cx + r*0.75_R8P, cy - r*0.75_R8P, lw, rgba)
      case (3_I4P) ! *
         call draw_segment_aa(self%fb, self%clip, cx - r, cy, cx + r, cy, lw, rgba)
         call draw_segment_aa(self%fb, self%clip, cx, cy - r, cx, cy + r, lw, rgba)
         call draw_segment_aa(self%fb, self%clip, cx - r*0.7_R8P, cy - r*0.7_R8P, cx + r*0.7_R8P, cy + r*0.7_R8P, lw, rgba)
         call draw_segment_aa(self%fb, self%clip, cx - r*0.7_R8P, cy + r*0.7_R8P, cx + r*0.7_R8P, cy - r*0.7_R8P, lw, rgba)
      case (4_I4P) ! open square
         call self%rect(cx - r, cy - r, 2.0_R8P*r, 2.0_R8P*r, color, 'none', lw)
      case (5_I4P) ! filled square
         call self%rect(cx - r, cy - r, 2.0_R8P*r, 2.0_R8P*r, 'none', color, 0.0_R8P)
      case (6_I4P) ! open circle
         call draw_ring_aa(self%fb, self%clip, cx, cy, r, lw, rgba)
      case (8_I4P, 9_I4P) ! up triangle
         px(1:3) = [cx, cx + r, cx - r] ; py(1:3) = [cy - r, cy + r*0.8_R8P, cy + r*0.8_R8P]
         if (ptype == 9_I4P) then
            call self%polygon(px(1:3), py(1:3), color, 1.0_R8P, 'none', 0.0_R8P)
         else
            call self%polygon(px(1:3), py(1:3), 'none', 0.0_R8P, color, lw)
         endif
      case (10_I4P, 11_I4P) ! down triangle
         px(1:3) = [cx, cx + r, cx - r] ; py(1:3) = [cy + r, cy - r*0.8_R8P, cy - r*0.8_R8P]
         if (ptype == 11_I4P) then
            call self%polygon(px(1:3), py(1:3), color, 1.0_R8P, 'none', 0.0_R8P)
         else
            call self%polygon(px(1:3), py(1:3), 'none', 0.0_R8P, color, lw)
         endif
      case (12_I4P, 13_I4P) ! diamond
         px = [cx, cx + r, cx, cx - r] ; py = [cy - r, cy, cy + r, cy]
         if (ptype == 13_I4P) then
            call self%polygon(px, py, color, 1.0_R8P, 'none', 0.0_R8P)
         else
            call self%polygon(px, py, 'none', 0.0_R8P, color, lw)
         endif
      case default ! filled circle (pt 0, 7, 14, 15)
         call draw_disc_aa(self%fb, self%clip, cx, cy, r, rgba)
      endselect
   enddo
   endsubroutine dots

   subroutine image(self, x0, y0, x1, y1, rgba)
   !< Blit RGBA image `(4, iw, ih)` into `[x0..x1, y0..y1]` [px] with nearest or bilinear filtering.
   class(backend_png), intent(inout) :: self        !< Device.
   real(R8P),          intent(in)    :: x0, y0, x1, y1 !< Corners [px].
   integer(I4P),       intent(in)    :: rgba(:,:,:) !< Source RGBA `(4, iw, ih)`.
   integer(I4P)                      :: iw, ih, px0, py0, px1, py1, ix, iy, sx, sy, sx1, sy1, c, pix(4) !< Indexing.
   real(R8P)                         :: xa, xb, ya, yb, u, v, fx, fy, tx, ty, w00, w10, w01, w11 !< Sampling.

   if (.not. allocated(self%fb)) return
   iw = size(rgba, 2, kind=I4P) ; ih = size(rgba, 3, kind=I4P)
   if (iw < 1_I4P .or. ih < 1_I4P) return
   xa = min(x0, x1) ; xb = max(x0, x1)
   ya = min(y0, y1) ; yb = max(y0, y1)
   if (xb - xa <= 1.0e-9_R8P .or. yb - ya <= 1.0e-9_R8P) return
   px0 = max(self%clip(1), int(floor(xa), I4P) + 1_I4P)
   py0 = max(self%clip(2), int(floor(ya), I4P) + 1_I4P)
   px1 = min(self%clip(3), int(ceiling(xb), I4P))
   py1 = min(self%clip(4), int(ceiling(yb), I4P))

   do iy = py0, py1
      v = (real(iy, R8P) - 0.5_R8P - y0) / (y1 - y0)
      if (v < 0.0_R8P .or. v > 1.0_R8P) cycle
      do ix = px0, px1
         u = (real(ix, R8P) - 0.5_R8P - x0) / (x1 - x0)
         if (u < 0.0_R8P .or. u > 1.0_R8P) cycle
         if (self%smooth_images .and. iw > 1_I4P .and. ih > 1_I4P) then
            fx = min(max(u * real(iw, R8P) - 0.5_R8P, 0.0_R8P), real(iw - 1_I4P, R8P))
            fy = min(max(v * real(ih, R8P) - 0.5_R8P, 0.0_R8P), real(ih - 1_I4P, R8P))
            sx = int(fx, I4P) + 1_I4P ; sy = int(fy, I4P) + 1_I4P
            sx1 = min(sx + 1_I4P, iw) ; sy1 = min(sy + 1_I4P, ih)
            tx = fx - real(sx - 1_I4P, R8P) ; ty = fy - real(sy - 1_I4P, R8P)
            w00 = (1.0_R8P - tx) * (1.0_R8P - ty) ; w10 = tx * (1.0_R8P - ty)
            w01 = (1.0_R8P - tx) * ty             ; w11 = tx * ty
            do c = 1_I4P, 4_I4P
               pix(c) = nint(w00 * rgba(c, sx, sy) + w10 * rgba(c, sx1, sy) + &
                             w01 * rgba(c, sx, sy1) + w11 * rgba(c, sx1, sy1), I4P)
            enddo
         else
            sx = min(max(int(floor(u * real(iw, R8P)), I4P) + 1_I4P, 1_I4P), iw)
            sy = min(max(int(floor(v * real(ih, R8P)), I4P) + 1_I4P, 1_I4P), ih)
            pix = rgba(:, sx, sy)
         endif
         call blend_pixel(self%fb, ix, iy, pix, 1.0_R8P)
      enddo
   enddo
   endsubroutine image

   !--- Text & TeX math glyph rasterization ----------------------------------------------------------------------------

   pure function resolved_face(self) result(face)
   !< Resolve compiled-in font face (1..8) combining element font and page family.
   class(backend_png), intent(in) :: self !< Device.
   integer(I4P)                   :: face !< Face 1..8.
   type(font_object)              :: f    !< Combined font.

   f = self%font
   if (len_trim(f%family) == 0) f%family = self%page_family
   face = face_of(f)
   endfunction resolved_face

   subroutine text(self, x, y, string, anchor, sup, rotate, color)
   !< Rasterize UTF-8 text (enhanced markup + TeX `$...$` math) using compiled-in vector glyph outlines.
   class(backend_png), intent(inout)        :: self   !< Device.
   real(R8P),          intent(in)           :: x, y   !< Baseline anchor [px].
   character(len=*),   intent(in)           :: string !< Text.
   character(len=*),   intent(in)           :: anchor !< `start`, `middle`, or `end`.
   character(len=*),   intent(in), optional :: sup    !< Superscript.
   real(R8P),          intent(in), optional :: rotate !< Clockwise rotation [deg].
   character(len=*),   intent(in), optional :: color  !< Ink color.
   type(placed_glyph), allocatable          :: placed(:) !< Laid-out glyphs & math rules.
   character(len=:), allocatable            :: sup_s, col_s !< Resolved optional strings.
   integer(I4P)                             :: face, count, j, rgba(4), bg_rgba(4) !< Layout & colors.
   real(R8P)                                :: base, width, start, rot, cs, sn, along, upm, sc !< Transform.
   real(R8P)                                :: bx(4), by(4), gx, gy, px, py !< Box & glyph coords.
   integer(I4P), allocatable                :: ops(:), pts(:) !< Outline vectors.
   logical                                  :: vis, bg_vis, do_math, do_markup !< Flags.

   if (.not. allocated(self%fb)) return
   sup_s = ''
   if (present(sup)) sup_s = sup
   if (len(string) == 0 .and. len(sup_s) == 0) return
   col_s = self%theme%frame
   if (present(color)) then
      if (len_trim(color) > 0) col_s = self%theme%map(color)
   endif
   call parse_color(col_s, 1.0_R8P, rgba, vis)
   if (.not. vis) return

   face = resolved_face(self)
   base = self%font%size_px(self%text_size)
   rot = 0.0_R8P
   if (present(rotate)) rot = rotate
   cs = cos(rot * PI / 180.0_R8P)
   sn = sin(rot * PI / 180.0_R8P)
   do_math = (.not. self%literal) .and. has_math(string)
   do_markup = self%enhanced .and. (.not. self%literal) .and. has_markup(string)

   call layout_text(string, do_markup, face, base, sup_s, placed, count, width, math=do_math)
   start = 0.0_R8P
   if (anchor == 'middle') start = -0.5_R8P * width
   if (anchor == 'end') start = -width

   if (self%boxed .and. width > 0.0_R8P) then
      call parse_color(self%theme%background, 1.0_R8P, bg_rgba, bg_vis)
      if (bg_vis) then
         bx = [start - 2.0_R8P, start + width + 2.0_R8P, start + width + 2.0_R8P, start - 2.0_R8P]
         by = [-0.85_R8P * base, -0.85_R8P * base, 0.25_R8P * base, 0.25_R8P * base]
         do j = 1_I4P, 4_I4P
            px = x + cs * bx(j) - sn * by(j)
            py = y + sn * bx(j) + cs * by(j)
            bx(j) = px ; by(j) = py
         enddo
         call self%polygon(bx, by, self%theme%background, 1.0_R8P, 'none', 0.0_R8P)
      endif
   endif

   do j = 1_I4P, count
      along = start + placed(j)%x
      if (placed(j)%face == 0_I4P) then
         ! Math rule (fraction bar, radical overbar)
         if (placed(j)%width > 0.0_R8P .and. placed(j)%height > 0.0_R8P) then
            bx = [along, along + placed(j)%width, along + placed(j)%width, along]
            by = [placed(j)%y, placed(j)%y, placed(j)%y + placed(j)%height, placed(j)%y + placed(j)%height]
            do face = 1_I4P, 4_I4P
               px = x + cs * bx(face) - sn * by(face)
               py = y + sn * bx(face) + cs * by(face)
               bx(face) = q16(px) ; by(face) = q16(py)
            enddo
            call rasterize_contours(self%fb, self%clip, bx, by, [1_I4P], [4_I4P], 1_I4P, rgba)
         endif
      elseif (placed(j)%glyph > 0_I4P) then
         if (placed(j)%face == MATH_FACE) then
            call math_outline(placed(j)%glyph, ops, pts)
            upm = real(MATH_UPM, R8P)
         else
            call glyph_outline(placed(j)%face, placed(j)%glyph, ops, pts)
            upm = real(face_upm(placed(j)%face), R8P)
         endif
         if (allocated(ops) .and. size(ops) > 0) then
            sc = placed(j)%size / max(upm, 1.0_R8P)
            gx = along ; gy = placed(j)%y
            call rasterize_glyph_outline(self%fb, self%clip, ops, pts, sc, x, y, gx, gy, cs, sn, rgba)
         endif
      endif
   enddo
   endsubroutine text

   pure function text_width(self, string, sup, font_size) result(width)
   !< Width of `string` with superscript `sup` [px], identical to `backend_svg` / `backend_pdf`.
   class(backend_png), intent(in) :: self      !< Device.
   character(len=*),   intent(in) :: string    !< Text.
   character(len=*),   intent(in) :: sup       !< Superscript.
   real(R8P),          intent(in) :: font_size !< Font size [px].
   real(R8P)                      :: width     !< Width [px].
   integer(I4P)                   :: face      !< Resolved face.
   real(R8P)                      :: size_v    !< Resolved size.

   face = resolved_face(self)
   size_v = self%font%size_px(font_size)
   if (.not. self%literal .and. has_math(string)) then
      width = math_text_width(string, self%enhanced .and. has_markup(string), face, size_v, sup)
   elseif (self%enhanced .and. .not. self%literal .and. has_markup(string)) then
      width = markup_width(string, size_v, face) + text_advance(sup, face, 0.75_R8P * size_v)
   else
      width = text_advance(string, face, size_v) + text_advance(sup, face, 0.75_R8P * size_v)
   endif
   endfunction text_width

   pure function rotates_text(self) result(yes)
   !< PNG backend supports arbitrary label rotation.
   class(backend_png), intent(in) :: self !< Device.
   logical                        :: yes  !< True.

   yes = .true.
   endfunction rotates_text

   !--- Unit-square data primitives (clipped to plot area) -------------------------------------------------------------

   subroutine data_polyline(self, x, y, color, line_width, dasharray)
   !< Clipped polyline in unit-square plot coordinates.
   class(backend_png), intent(inout) :: self       !< Device.
   real(R8P),          intent(in)    :: x(:), y(:) !< Unit-square coords.
   character(len=*),   intent(in)    :: color, dasharray !< Style.
   real(R8P),          intent(in)    :: line_width !< Width [px].
   real(R8P), allocatable            :: px(:), py(:) !< Page pixels.

   px = self%area(1) + x * self%area(3)
   py = self%area(2) + (1.0_R8P - y) * self%area(4)
   call self%polyline(px, py, color, line_width, dasharray)
   endsubroutine data_polyline

   subroutine data_dots(self, x, y, color, diameter, pt, line_width)
   !< Clipped dots/markers in unit-square plot coordinates.
   class(backend_png), intent(inout)        :: self       !< Device.
   real(R8P),          intent(in)           :: x(:), y(:) !< Unit-square coords.
   character(len=*),   intent(in)           :: color      !< Color.
   real(R8P),          intent(in)           :: diameter   !< Diameter [px].
   integer(I4P),       intent(in), optional :: pt         !< Point type.
   real(R8P),          intent(in), optional :: line_width !< Stroke width [px].
   real(R8P), allocatable                   :: px(:), py(:) !< Page pixels.

   px = self%area(1) + x * self%area(3)
   py = self%area(2) + (1.0_R8P - y) * self%area(4)
   call self%dots(px, py, color, diameter, pt, line_width)
   endsubroutine data_dots

   subroutine data_polygon(self, x, y, fill, opacity, stroke, line_width, ghost)
   !< Clipped filled polygon in unit-square plot coordinates.
   class(backend_png), intent(inout)        :: self       !< Device.
   real(R8P),          intent(in)           :: x(:), y(:) !< Unit-square vertices.
   character(len=*),   intent(in)           :: fill, stroke !< Colors.
   real(R8P),          intent(in)           :: opacity, line_width !< Style.
   logical,            intent(in), optional :: ghost      !< Ghost cell.
   real(R8P), allocatable                   :: px(:), py(:) !< Page pixels.

   px = self%area(1) + x * self%area(3)
   py = self%area(2) + (1.0_R8P - y) * self%area(4)
   call self%polygon(px, py, fill, opacity, stroke, line_width, ghost)
   endsubroutine data_polygon

   subroutine data_image(self, x0, y0, x1, y1, rgba)
   !< Clipped raster image in unit-square plot coordinates (`y0` bottom, `y1` top; `rgba` rows top-to-bottom).
   class(backend_png), intent(inout) :: self        !< Device.
   real(R8P),          intent(in)    :: x0, y0, x1, y1 !< Unit-square corners.
   integer(I4P),       intent(in)    :: rgba(:,:,:) !< Pixels.

   call self%image(self%area(1) + x0 * self%area(3), self%area(2) + (1.0_R8P - y1) * self%area(4), &
                   self%area(1) + x1 * self%area(3), self%area(2) + (1.0_R8P - y0) * self%area(4), rgba)
   endsubroutine data_image

   subroutine data_bars(self, x1, y1, x2, y2, color, line_width, cap, vertical)
   !< Clipped error bars with caps in unit-square coordinates.
   class(backend_png), intent(inout) :: self       !< Device.
   real(R8P),          intent(in)    :: x1(:), y1(:), x2(:), y2(:) !< Ends.
   character(len=*),   intent(in)    :: color      !< Color.
   real(R8P),          intent(in)    :: line_width, cap !< Width and cap [px].
   logical,            intent(in)    :: vertical   !< Orientation.
   integer(I4P)                      :: k, n       !< Counters.
   real(R8P)                         :: ax, ay, bx, by, h !< Pixel coords.

   n = min(size(x1, kind=I4P), size(y1, kind=I4P), size(x2, kind=I4P), size(y2, kind=I4P))
   h = 0.5_R8P * max(cap, 0.0_R8P)
   do k = 1_I4P, n
      ax = self%area(1) + x1(k) * self%area(3) ; ay = self%area(2) + (1.0_R8P - y1(k)) * self%area(4)
      bx = self%area(1) + x2(k) * self%area(3) ; by = self%area(2) + (1.0_R8P - y2(k)) * self%area(4)
      call self%polyline([ax, bx], [ay, by], color, line_width, '')
      if (h > 0.0_R8P) then
         if (vertical) then
            call self%polyline([ax - h, ax + h], [ay, ay], color, line_width, '')
            call self%polyline([bx - h, bx + h], [by, by], color, line_width, '')
         else
            call self%polyline([ax, ax], [ay - h, ay + h], color, line_width, '')
            call self%polyline([bx, bx], [by - h, by + h], color, line_width, '')
         endif
      endif
   enddo
   endsubroutine data_bars

   subroutine data_arrows(self, x1, y1, x2, y2, color, line_width, head, filled)
   !< Clipped vector arrows with gnuplot arrowheads in unit-square coordinates.
   class(backend_png), intent(inout) :: self       !< Device.
   real(R8P),          intent(in)    :: x1(:), y1(:), x2(:), y2(:) !< Shafts.
   character(len=*),   intent(in)    :: color      !< Color.
   real(R8P),          intent(in)    :: line_width !< Width [px].
   integer(I4P),       intent(in)    :: head       !< Heads: 0 none, 1 end, 2 start, 3 both.
   logical,            intent(in)    :: filled     !< Filled heads.
   integer(I4P)                      :: k, n       !< Counters.
   real(R8P)                         :: ax, ay, bx, by, barbs(2, 2) !< Geometry.

   n = min(size(x1, kind=I4P), size(y1, kind=I4P), size(x2, kind=I4P), size(y2, kind=I4P))
   do k = 1_I4P, n
      ax = self%area(1) + x1(k) * self%area(3) ; ay = self%area(2) + (1.0_R8P - y1(k)) * self%area(4)
      bx = self%area(1) + x2(k) * self%area(3) ; by = self%area(2) + (1.0_R8P - y2(k)) * self%area(4)
      call self%polyline([ax, bx], [ay, by], color, line_width, '')
      if (head == 1_I4P .or. head == 3_I4P) call draw_one_head([ax, ay], [bx, by])
      if (head == 2_I4P .or. head == 3_I4P) call draw_one_head([bx, by], [ax, ay])
   enddo
   contains
      subroutine draw_one_head(tail, tip)
      real(R8P), intent(in) :: tail(2), tip(2)
      if (any(self%head_px > 0.0_R8P)) then
         call sized_head(tail, tip, self%head_px(1), self%head_px(2), barbs, fixed=self%head_fixed)
      else
         call arrow_head(tail, tip, barbs)
      endif
      if (filled) then
         call self%polygon([tip(1), barbs(1, 1), barbs(1, 2)], [tip(2), barbs(2, 1), barbs(2, 2)], &
                           color, 1.0_R8P, 'none', 0.0_R8P)
      else
         call self%polyline([barbs(1, 1), tip(1), barbs(1, 2)], [barbs(2, 1), tip(2), barbs(2, 2)], &
                            color, line_width, '')
      endif
      endsubroutine draw_one_head
   endsubroutine data_arrows

   subroutine data_label(self, x, y, string, anchor, rotate, color, dx, dy)
   !< Clipped label placed at unit-square `(x, y)` plus pixel offset `(dx, dy)`.
   class(backend_png), intent(inout) :: self       !< Device.
   real(R8P),          intent(in)    :: x, y       !< Unit-square coords.
   character(len=*),   intent(in)    :: string, anchor !< Text & anchor.
   real(R8P),          intent(in)    :: rotate     !< Rotation [deg, counterclockwise].
   character(len=*),   intent(in)    :: color      !< Ink color.
   real(R8P),          intent(in)    :: dx, dy     !< Pixel offsets.
   real(R8P)                         :: px, py     !< Pixel position.

   px = self%area(1) + x * self%area(3) + dx
   py = self%area(2) + (1.0_R8P - y) * self%area(4) + dy
   call self%text(px, py, string, anchor, rotate=-rotate, color=color)
   endsubroutine data_label

   !--- Low-level deterministic rasterization kernels ------------------------------------------------------------------

   elemental function q16(v) result(r)
   !< Quantize coordinate `v` to 1/16-pixel steps so gfortran, nvfortran, and ifx rasterize identically.
   real(R8P), intent(in) :: v !< Coordinate [px].
   real(R8P)             :: r !< Quantized coordinate [px].

   r = real(nint(v * QUANT_SCALE), R8P) / QUANT_SCALE
   endfunction q16

   pure subroutine parse_color(spec, opacity, rgba, visible)
   !< Parse SVG/CSS color `spec` (`#rgb`, `#rrggbb`, `#rrggbbaa`, named colors, `none`) with `opacity` into RGBA 0..255.
   character(len=*), intent(in)  :: spec    !< Color text.
   real(R8P),        intent(in)  :: opacity !< Opacity multiplier in [0, 1].
   integer(I4P),     intent(out) :: rgba(4) !< RGBA 0..255.
   logical,          intent(out) :: visible !< False if `'none'` or alpha == 0.
   character(len=:), allocatable :: s       !< Trimmed spec.
   integer(I4P)                  :: c(3), a, ios !< Channels.
   logical                       :: ok      !< Recognized.

   s = trim(adjustl(spec))
   rgba = [0_I4P, 0_I4P, 0_I4P, 0_I4P]
   visible = .false.
   if (len(s) == 0 .or. s == 'none' .or. opacity <= 0.0_R8P) return
   a = 255_I4P
   if (len(s) == 9 .and. s(1:1) == '#') then
      call named_color(s(1:7), c, ok)
      read(s(8:9), '(Z2)', iostat=ios) a
      if (ios /= 0_I4P) a = 255_I4P
   else
      call named_color(s, c, ok)
   endif
   if (.not. ok) c = 0_I4P
   a = min(max(nint(real(a, R8P) * min(max(opacity, 0.0_R8P), 1.0_R8P), I4P), 0_I4P), 255_I4P)
   rgba = [c(1), c(2), c(3), a]
   visible = a > 0_I4P
   endsubroutine parse_color

   pure subroutine parse_dasharray(spec, dashes, ndash)
   !< Parse space- or comma-separated SVG dash pattern into positive lengths.
   character(len=*), intent(in)  :: spec       !< Dash string.
   real(R8P),        intent(out) :: dashes(16) !< Lengths [px].
   integer(I4P),     intent(out) :: ndash      !< Count (0 = solid).
   integer(I4P)                  :: i, j, n, ios !< Cursors.
   real(R8P)                     :: v          !< Parsed value.

   ndash = 0_I4P ; dashes = 0.0_R8P
   n = len_trim(spec)
   if (n == 0_I4P) return
   i = 1_I4P
   do while (i <= n .and. ndash < 16_I4P)
      do while (i <= n)
         if (spec(i:i) /= ' ' .and. spec(i:i) /= ',') exit
         i = i + 1_I4P
      enddo
      if (i > n) exit
      j = i
      do while (j <= n)
         if (spec(j:j) == ' ' .or. spec(j:j) == ',') exit
         j = j + 1_I4P
      enddo
      read(spec(i:j - 1), *, iostat=ios) v
      if (ios == 0_I4P .and. v > 0.0_R8P) then
         ndash = ndash + 1_I4P
         dashes(ndash) = v
      endif
      i = j + 1_I4P
   enddo
   if (mod(ndash, 2_I4P) == 1_I4P .and. 2_I4P * ndash <= 16_I4P) then
      dashes(ndash + 1_I4P:2_I4P * ndash) = dashes(1:ndash)
      ndash = 2_I4P * ndash
   endif
   endsubroutine parse_dasharray

   pure subroutine blend_pixel(fb, ix, iy, rgba, cov)
   !< Porter-Duff source-over alpha blend of `rgba` weighted by coverage `cov` in `[0, 1]` onto `fb(:, ix, iy)`.
   integer(I4P), intent(inout) :: fb(:,:,:) !< Framebuffer `(4, w, h)`.
   integer(I4P), intent(in)    :: ix, iy    !< 1-based pixel coordinates.
   integer(I4P), intent(in)    :: rgba(4)   !< Source color (0..255).
   real(R8P),    intent(in)    :: cov       !< Anti-aliasing coverage in `[0, 1]`.
   integer(I4P)                :: sa, da, oa, inv_sa, c !< Integer alpha channels.

   sa = min(max(nint(real(rgba(4), R8P) * cov, I4P), 0_I4P), 255_I4P)
   if (sa == 0_I4P) return
   if (sa == 255_I4P) then
      fb(:, ix, iy) = [rgba(1), rgba(2), rgba(3), 255_I4P]
      return
   endif
   da = fb(4, ix, iy)
   inv_sa = 255_I4P - sa
   oa = sa + (da * inv_sa + 127_I4P) / 255_I4P
   if (oa == 0_I4P) then
      fb(:, ix, iy) = 0_I4P
      return
   endif
   do c = 1_I4P, 3_I4P
      fb(c, ix, iy) = min(255_I4P, (rgba(c) * sa * 255_I4P + fb(c, ix, iy) * da * inv_sa + oa * 127_I4P) / (oa * 255_I4P))
   enddo
   fb(4, ix, iy) = min(255_I4P, oa)
   endsubroutine blend_pixel

   pure subroutine draw_segment_aa(fb, clip, x0, y0, x1, y1, lw, rgba)
   !< SDF capsule anti-aliased line segment from `(x0, y0)` to `(x1, y1)` of width `lw` [px].
   integer(I4P), intent(inout) :: fb(:,:,:) !< Framebuffer.
   integer(I4P), intent(in)    :: clip(4)   !< Clip `[x0, y0, x1, y1]`.
   real(R8P),    intent(in)    :: x0, y0, x1, y1, lw !< Segment & width.
   integer(I4P), intent(in)    :: rgba(4)   !< Color.
   real(R8P)                   :: dx, dy, len2, rad, px, py, t, d, cov !< SDF geometry.
   integer(I4P)                :: bx0, by0, bx1, by1, ix, iy !< Bounding box.

   rad = 0.5_R8P * lw
   bx0 = max(clip(1), int(floor(min(x0, x1) - rad - 1.0_R8P), I4P) + 1_I4P)
   by0 = max(clip(2), int(floor(min(y0, y1) - rad - 1.0_R8P), I4P) + 1_I4P)
   bx1 = min(clip(3), int(ceiling(max(x0, x1) + rad + 1.0_R8P), I4P))
   by1 = min(clip(4), int(ceiling(max(y0, y1) + rad + 1.0_R8P), I4P))
   if (bx0 > bx1 .or. by0 > by1) return
   dx = x1 - x0 ; dy = y1 - y0
   len2 = dx * dx + dy * dy
   do iy = by0, by1
      py = real(iy, R8P) - 0.5_R8P
      do ix = bx0, bx1
         px = real(ix, R8P) - 0.5_R8P
         if (len2 <= 1.0e-12_R8P) then
            d = hypot(px - x0, py - y0)
         else
            t = min(max(((px - x0) * dx + (py - y0) * dy) / len2, 0.0_R8P), 1.0_R8P)
            d = hypot(px - (x0 + t * dx), py - (y0 + t * dy))
         endif
         cov = min(max(rad + 0.5_R8P - d, 0.0_R8P), 1.0_R8P)
         if (cov > 0.0_R8P) call blend_pixel(fb, ix, iy, rgba, cov)
      enddo
   enddo
   endsubroutine draw_segment_aa

   pure subroutine draw_disc_aa(fb, clip, cx, cy, rad, rgba)
   !< Anti-aliased filled circle.
   integer(I4P), intent(inout) :: fb(:,:,:)
   integer(I4P), intent(in)    :: clip(4), rgba(4)
   real(R8P),    intent(in)    :: cx, cy, rad
   integer(I4P)                :: bx0, by0, bx1, by1, ix, iy
   real(R8P)                   :: d, cov

   bx0 = max(clip(1), int(floor(cx - rad - 1.0_R8P), I4P) + 1_I4P)
   by0 = max(clip(2), int(floor(cy - rad - 1.0_R8P), I4P) + 1_I4P)
   bx1 = min(clip(3), int(ceiling(cx + rad + 1.0_R8P), I4P))
   by1 = min(clip(4), int(ceiling(cy + rad + 1.0_R8P), I4P))
   do iy = by0, by1
      do ix = bx0, bx1
         d = hypot(real(ix, R8P) - 0.5_R8P - cx, real(iy, R8P) - 0.5_R8P - cy)
         cov = min(max(rad + 0.5_R8P - d, 0.0_R8P), 1.0_R8P)
         if (cov > 0.0_R8P) call blend_pixel(fb, ix, iy, rgba, cov)
      enddo
   enddo
   endsubroutine draw_disc_aa

   pure subroutine draw_ring_aa(fb, clip, cx, cy, rad, lw, rgba)
   !< Anti-aliased stroked circle.
   integer(I4P), intent(inout) :: fb(:,:,:)
   integer(I4P), intent(in)    :: clip(4), rgba(4)
   real(R8P),    intent(in)    :: cx, cy, rad, lw
   integer(I4P)                :: bx0, by0, bx1, by1, ix, iy
   real(R8P)                   :: d, cov, hlw

   hlw = 0.5_R8P * lw
   bx0 = max(clip(1), int(floor(cx - rad - hlw - 1.0_R8P), I4P) + 1_I4P)
   by0 = max(clip(2), int(floor(cy - rad - hlw - 1.0_R8P), I4P) + 1_I4P)
   bx1 = min(clip(3), int(ceiling(cx + rad + hlw + 1.0_R8P), I4P))
   by1 = min(clip(4), int(ceiling(cy + rad + hlw + 1.0_R8P), I4P))
   do iy = by0, by1
      do ix = bx0, bx1
         d = abs(hypot(real(ix, R8P) - 0.5_R8P - cx, real(iy, R8P) - 0.5_R8P - cy) - rad)
         cov = min(max(hlw + 0.5_R8P - d, 0.0_R8P), 1.0_R8P)
         if (cov > 0.0_R8P) call blend_pixel(fb, ix, iy, rgba, cov)
      enddo
   enddo
   endsubroutine draw_ring_aa

   pure subroutine rasterize_contours(fb, clip, vx, vy, starts, lens, ncont, rgba)
   !< 4x4 supersampled non-zero-winding scanline rasterizer for arbitrary multi-contour polygons & glyph outlines.
   integer(I4P), intent(inout) :: fb(:,:,:) !< Framebuffer.
   integer(I4P), intent(in)    :: clip(4)   !< Clip `[x0, y0, x1, y1]`.
   real(R8P),    intent(in)    :: vx(:), vy(:) !< Concatenated contour vertices.
   integer(I4P), intent(in)    :: starts(:), lens(:), ncont !< Contour descriptors.
   integer(I4P), intent(in)    :: rgba(4)   !< Fill color.
   integer(I4P)                :: bx0, by0, bx1, by1, iy, ix, sy, c, k, i0, i1, m, ncross, wind !< Scanline vars.
   integer(I4P)                :: row_hits(clip(1):clip(3)), j, dir_v !< Coverage accumulator.
   real(R8P)                   :: scan_y, y0, y1, x0, x1, xc, sx, inv_ss, x_sub(SSAA) !< Sub-pixel coords.
   real(R8P),    allocatable   :: cx_arr(:) !< Crossing x coordinates.
   integer(I4P), allocatable   :: cd_arr(:) !< Crossing winding directions (+1 / -1).
   integer(I4P)                :: max_edges, key_d !< Edge upper bound.
   real(R8P)                   :: key_x     !< Insertion sort key.

   if (ncont < 1_I4P .or. size(vx) < 3_I4P) return
   bx0 = max(clip(1), int(floor(minval(vx)), I4P) + 1_I4P)
   by0 = max(clip(2), int(floor(minval(vy)), I4P) + 1_I4P)
   bx1 = min(clip(3), int(ceiling(maxval(vx)), I4P))
   by1 = min(clip(4), int(ceiling(maxval(vy)), I4P))
   if (bx0 > bx1 .or. by0 > by1) return

   max_edges = sum(lens(1:ncont))
   allocate(cx_arr(max_edges), cd_arr(max_edges))
   inv_ss = 1.0_R8P / real(SSAA * SSAA, R8P)
   do sy = 1_I4P, SSAA
      x_sub(sy) = (real(sy, R8P) - 0.5_R8P) / real(SSAA, R8P)
   enddo

   do iy = by0, by1
      row_hits(bx0:bx1) = 0_I4P
      do sy = 1_I4P, SSAA
         scan_y = real(iy - 1_I4P, R8P) + x_sub(sy)
         ncross = 0_I4P
         do c = 1_I4P, ncont
            m = lens(c)
            if (m < 3_I4P) cycle
            do k = 1_I4P, m
               i0 = starts(c) + k - 1_I4P
               i1 = starts(c) + mod(k, m)
               y0 = vy(i0) ; y1 = vy(i1)
               if ((y0 <= scan_y .and. y1 > scan_y) .or. (y1 <= scan_y .and. y0 > scan_y)) then
                  x0 = vx(i0) ; x1 = vx(i1)
                  xc = x0 + (scan_y - y0) * (x1 - x0) / (y1 - y0)
                  dir_v = merge(1_I4P, -1_I4P, y1 > y0)
                  ncross = ncross + 1_I4P
                  cx_arr(ncross) = xc
                  cd_arr(ncross) = dir_v
               endif
            enddo
         enddo
         if (ncross < 2_I4P) cycle
         ! Sort crossings ascending in x (typically 2..8 crossings per scanline)
         do k = 2_I4P, ncross
            key_x = cx_arr(k) ; key_d = cd_arr(k)
            j = k - 1_I4P
            do while (j >= 1_I4P)
               if (cx_arr(j) <= key_x) exit
               cx_arr(j + 1_I4P) = cx_arr(j)
               cd_arr(j + 1_I4P) = cd_arr(j)
               j = j - 1_I4P
            enddo
            cx_arr(j + 1_I4P) = key_x ; cd_arr(j + 1_I4P) = key_d
         enddo
         ! Accumulate non-zero winding coverage across sub-pixel x samples
         wind = 0_I4P
         j = 1_I4P
         do ix = bx0, bx1
            do k = 1_I4P, SSAA
               sx = real(ix - 1_I4P, R8P) + x_sub(k)
               do while (j <= ncross)
                  if (cx_arr(j) > sx) exit
                  wind = wind + cd_arr(j)
                  j = j + 1_I4P
               enddo
               if (wind /= 0_I4P) row_hits(ix) = row_hits(ix) + 1_I4P
            enddo
         enddo
      enddo
      do ix = bx0, bx1
         if (row_hits(ix) > 0_I4P) call blend_pixel(fb, ix, iy, rgba, real(row_hits(ix), R8P) * inv_ss)
      enddo
   enddo
   endsubroutine rasterize_contours

   pure subroutine rasterize_glyph_outline(fb, clip, ops, pts, sc, ax, ay, gx, gy, cs, sn, rgba)
   !< Flatten compiled-in vector glyph outline (`0=move, 1=line, 2=quad, 3=cubic, 4=close`) and rasterize with 4x4 SSAA.
   integer(I4P), intent(inout) :: fb(:,:,:)     !< Framebuffer.
   integer(I4P), intent(in)    :: clip(4)       !< Clip box.
   integer(I4P), intent(in)    :: ops(:), pts(:) !< Glyph ops & coordinate pairs (font units, y up).
   real(R8P),    intent(in)    :: sc, ax, ay, gx, gy, cs, sn !< Glyph scale, anchor, baseline offset, rotation.
   integer(I4P), intent(in)    :: rgba(4)       !< Ink color.
   integer(I4P), parameter     :: Q_STEPS = 5_I4P, C_STEPS = 7_I4P
   real(R8P),    allocatable   :: vx(:), vy(:)  !< Flattened polygon vertices.
   integer(I4P), allocatable   :: starts(:), lens(:) !< Contour tables.
   integer(I4P)                :: nops, cap, nvert, ncont, k, p, s !< Cursors.
   real(R8P)                   :: cx, cy, x1, y1, x2, y2, x3, y3, t, mt, u, v !< Bezier temps.

   nops = size(ops, kind=I4P)
   cap = max(64_I4P, nops * 8_I4P)
   allocate(vx(cap), vy(cap), starts(nops + 1_I4P), lens(nops + 1_I4P))
   nvert = 0_I4P ; ncont = 0_I4P ; p = 1_I4P
   cx = 0.0_R8P ; cy = 0.0_R8P

   do k = 1_I4P, nops
      select case (ops(k))
      case (0_I4P) ! moveTo
         if (ncont > 0_I4P) lens(ncont) = nvert - starts(ncont) + 1_I4P
         cx = real(pts(p), R8P) ; cy = real(pts(p + 1_I4P), R8P) ; p = p + 2_I4P
         ncont = ncont + 1_I4P
         starts(ncont) = nvert + 1_I4P
         lens(ncont) = 0_I4P
         call emit_pt(cx, cy, nvert, vx, vy)
      case (1_I4P) ! lineTo
         cx = real(pts(p), R8P) ; cy = real(pts(p + 1_I4P), R8P) ; p = p + 2_I4P
         call emit_pt(cx, cy, nvert, vx, vy)
      case (2_I4P) ! quadTo
         x1 = real(pts(p), R8P) ; y1 = real(pts(p + 1_I4P), R8P)
         x2 = real(pts(p + 2_I4P), R8P) ; y2 = real(pts(p + 3_I4P), R8P)
         p = p + 4_I4P
         do s = 1_I4P, Q_STEPS
            t = real(s, R8P) / real(Q_STEPS, R8P) ; mt = 1.0_R8P - t
            u = mt*mt*cx + 2.0_R8P*mt*t*x1 + t*t*x2
            v = mt*mt*cy + 2.0_R8P*mt*t*y1 + t*t*y2
            call emit_pt(u, v, nvert, vx, vy)
         enddo
         cx = x2 ; cy = y2
      case (3_I4P) ! cubicTo
         x1 = real(pts(p), R8P) ; y1 = real(pts(p + 1_I4P), R8P)
         x2 = real(pts(p + 2_I4P), R8P) ; y2 = real(pts(p + 3_I4P), R8P)
         x3 = real(pts(p + 4_I4P), R8P) ; y3 = real(pts(p + 5_I4P), R8P)
         p = p + 6_I4P
         do s = 1_I4P, C_STEPS
            t = real(s, R8P) / real(C_STEPS, R8P) ; mt = 1.0_R8P - t
            u = mt*mt*mt*cx + 3.0_R8P*mt*mt*t*x1 + 3.0_R8P*mt*t*t*x2 + t*t*t*x3
            v = mt*mt*mt*cy + 3.0_R8P*mt*mt*t*y1 + 3.0_R8P*mt*t*t*y2 + t*t*t*y3
            call emit_pt(u, v, nvert, vx, vy)
         enddo
         cx = x3 ; cy = y3
      case (4_I4P) ! closePath
         if (ncont > 0_I4P) lens(ncont) = nvert - starts(ncont) + 1_I4P
      endselect
   enddo
   if (ncont > 0_I4P .and. lens(ncont) == 0_I4P) lens(ncont) = nvert - starts(ncont) + 1_I4P
   if (ncont > 0_I4P .and. nvert >= 3_I4P) &
      call rasterize_contours(fb, clip, vx(1:nvert), vy(1:nvert), starts(1:ncont), lens(1:ncont), ncont, rgba)
   contains
      pure subroutine emit_pt(fx, fy, nv, ox, oy)
      !< Transform font-unit `(fx, fy)` (y up) to rotated quantized page pixel coordinates.
      real(R8P),    intent(in)    :: fx, fy      !< Font coordinates.
      integer(I4P), intent(inout) :: nv          !< Vertex counter.
      real(R8P),    intent(inout) :: ox(:), oy(:) !< Vertex buffers.
      real(R8P)                   :: lx, ly      !< Baseline-relative pixels.

      if (nv >= size(ox, kind=I4P)) return
      lx = gx + fx * sc
      ly = gy - fy * sc
      nv = nv + 1_I4P
      ox(nv) = q16(ax + cs * lx - sn * ly)
      oy(nv) = q16(ay + sn * lx + cs * ly)
      endsubroutine emit_pt
   endsubroutine rasterize_glyph_outline
endmodule foresight_backend_png
