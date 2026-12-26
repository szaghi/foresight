!< foresight_axes_draw, 2D series drawing, polar plots, parallel axes, spider and chart panels.
module foresight_axes_draw
!< foresight_axes_draw, 2D series drawing, polar plots, parallel axes, spider and chart panels.
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite, ieee_is_nan, ieee_quiet_nan, ieee_value
use foresight_annotations, only : arrow_object, draw_note_arrows => draw_arrows, draw_notes => draw_labels, draw_shapes, &
                                  has_shapes, label_object, pixmap_object, place_object, shape_object, &
                                  draw_pixmaps
use foresight_axis, only : axis_object, paxis_default
use foresight_view3d, only : map_geometry, map_layout, view3d_frame, view3d_lin, view3d_object, view3d_page, &
                             view3d_setup, view3d_xyz
use foresight_scene3d, only : scene3d_object
use foresight_pm3d, only : contour_slices, contourfill_polygons, lit_color, masked, packed_hex, pm3d_object, &
                            pm3d_polygons
use foresight_contour, only : contour_lines, contour_object
use foresight_dgrid3d, only : dgrid3d_object
use foresight_font, only : font_object
use foresight_time, only : now_seconds, strftime
use foresight_smooth, only : sorted
use foresight_enhanced, only : has_markup, markup_literal
use foresight_expression, only : expression_host, expression_object
use foresight_format, only : decimal_of, format_value, int_str, real_str
use foresight_backend, only : axes_view, backend_object
use foresight_palette, only : hex_color, named_color, palette_object, palette_words
use foresight_readout, only : DEFAULT_READOUT_FORMAT, last_finite, readout_check, readout_glass
use foresight_series, only : push, series_object
use foresight_sort, only : sort_r8
use foresight_style, only : dash_table, default_color, fill_style, FILL_EMPTY, FILL_PATTERN, FILL_SOLID, style_object, &
                            style_with, WITH_BOXES, &
                            WITH_CIRCLES, WITH_DOTS, WITH_FILLEDCURVES, WITH_FSTEPS, WITH_GAUGE, WITH_HISTEPS, &
                            WITH_FILLSTEPS, WITH_XERRORBARS, WITH_YERRORBARS, WITH_XYERRORBARS, WITH_XERRORLINES, &
                            WITH_YERRORLINES, WITH_XYERRORLINES, &
                            WITH_HISTOGRAMS, WITH_IMAGE, WITH_IMPULSES, WITH_LINES, WITH_LINESPOINTS, WITH_PIE, &
                            WITH_POINTS, WITH_RADAR, WITH_READOUT, WITH_ROSE, WITH_STEPS, WITH_BOXERRORBARS, WITH_PM3D, &
                            WITH_BOXXYERROR, WITH_CANDLESTICKS, WITH_FINANCEBARS, WITH_BOXPLOT, WITH_VECTORS, &
                            WITH_ARROWS, WITH_ELLIPSES, WITH_POLYGONS, WITH_LABELS, WITH_SECTORS, &
                            WITH_PARALLELAXES, WITH_SPIDERPLOT, WITH_MASK
use foresight_ticks, only : labels_attribute, linear_ticks, merge_list, MINOR_DEFAULT, push, tic_item, tick_object, &
                            tics_object, TICS_AUTO, TICS_FIXED, &
                           TICS_NONE
use penf, only : I4P, I8P, R4P, R8P

use foresight_axes_state
use foresight_axes_layout, only : chart_key, chart_key_width, draw_frame, place_plot_area

implicit none
private
public :: draw_series
public :: draw_pie
public :: draw_gauges
public :: draw_radar
public :: draw_rose
public :: draw_polar_grid
public :: draw_polar_axes
public :: parallel_axis
public :: render_parallel
public :: draw_parallel
public :: paxis_anchor
public :: draw_spider

contains
   subroutine draw_series(self, backend, s, xaxis, yaxis, area, font_size, only)
   !< Draw the `s`-th series in the plot area against its axes `xaxis` and `yaxis`; unplaceable points (NaN, non-positive
   !< on log axes) break the line. `only`: that point alone (the circles and vectors of the hidden3d painter).
   class(axes_state),    intent(in)    :: self     !< Panel.
   class(backend_object), intent(inout) :: backend  !< Output device.
   integer(I4P),          intent(in)    :: s        !< Series index.
   type(axis_object),     intent(in)    :: xaxis    !< Horizontal axis of the series.
   type(axis_object),     intent(in)    :: yaxis    !< Vertical axis of the series.
   real(R8P),             intent(in)    :: area(4)  !< Plot area: left, right, top, bottom [px].
   real(R8P),             intent(in)    :: font_size !< Font size [px], for the label offsets.
   integer(I4P), optional, intent(in)   :: only     !< The one point drawn.
   logical, allocatable                 :: valid(:) !< Placeable points.
   logical, allocatable                 :: marked(:) !< Points marked (`pointinterval`).
   real(R8P), allocatable               :: u(:)     !< Unit abscissae.
   real(R8P), allocatable               :: v(:)     !< Unit ordinates.
   integer(I4P)                         :: n        !< Number of points.
   integer(I4P)                         :: i1       !< First point of a run.
   integer(I4P)                         :: i2       !< Last point of a run.
   integer(I4P)                         :: i        !< Point counter.
   real(R8P), parameter                 :: CENTRE_TOL = 1.0e-9_R8P !< Rounding allowance at the border [unit].

   associate(series => self%series(s))
      n = size(series%x, kind=I4P)
      valid = series%valid(xaxis, yaxis)
      if (present(only)) then
         do i = 1_I4P, n
            if (i /= only) valid(i) = .false.
         enddo
      endif
      allocate(u(n), v(n))
      u = 0.0_R8P
      v = 0.0_R8P
      where (valid)
         u = xaxis%to_unit(series%x)
         v = yaxis%to_unit(series%y)
      endwhere
      if (series%style%with == WITH_IMAGE) then
         call draw_image
         return
      endif
      ! a mask is not drawn (gnuplot's `with mask`)
      if (series%style%with == WITH_MASK) return
      if (series%style%with == WITH_CIRCLES) then
         call draw_circles
         return
      endif
      if (series%style%with == WITH_BOXES .or. series%style%with == WITH_HISTOGRAMS) call draw_boxes
      if (series%style%with == WITH_HISTOGRAMS .and. allocated(series%bounds)) call draw_histogram_bars
      if (series%style%with == WITH_BOXERRORBARS) then
         call draw_boxes
         call draw_box_bars
      endif
      if (series%style%with == WITH_BOXXYERROR) call draw_rectangles
      select case (series%style%with)
      case (WITH_VECTORS, WITH_ARROWS)
         call draw_arrows
      case (WITH_ELLIPSES)
         call draw_ellipses
      case (WITH_POLYGONS, WITH_SECTORS)
         call draw_polygons
      case (WITH_LABELS)
         call draw_labels
      endselect
      if (series%style%with == WITH_CANDLESTICKS .or. series%style%with == WITH_FINANCEBARS .or. &
          series%style%with == WITH_BOXPLOT) call draw_candles
      if (series%style%with == WITH_FILLEDCURVES) call draw_fill
      if (series%style%with == WITH_FILLSTEPS) call draw_fillsteps
      if (series%style%draws_lines()) then
         i1 = 1_I4P
         do while (i1 <= n)
            if (.not. valid(i1)) then
               i1 = i1 + 1_I4P
               cycle
            endif
            i2 = i1
            do while (i2 < n)
               if (.not. valid(i2 + 1_I4P)) exit
               i2 = i2 + 1_I4P
            enddo
            if (allocated(series%colors)) then
               ! lc variable: each segment in the color of its end point (gnuplot); `none` (an undefined palette
               ! value) draws nothing
               do i = i1, i2 - 1_I4P
                  if (series%colors(i + 1_I4P) == 'none') cycle
                  call backend%data_polyline(u(i:i + 1_I4P), v(i:i + 1_I4P), trim(series%colors(i + 1_I4P)), &
                                             series%style%linewidth, series%style%dasharray(self%dashes))
               enddo
            elseif (i2 > i1 .or. series%style%with == WITH_HISTEPS) then
               call draw_run(i1, i2)
            endif
            i1 = i2 + 1_I4P
         enddo
      endif
      if (series%style%with == WITH_IMPULSES) call draw_impulses
      if (series%radial_bars) then
         call draw_radial_bars
      else
         if (series%style%draws_ybars()) call draw_bars(series%ylow, series%yhigh, yaxis, .true.)
         if (series%style%draws_xbars()) call draw_bars(series%xlow, series%xhigh, xaxis, .false.)
      endif
      if (series%style%draws_points() .and. any(valid)) then
         ! `pointinterval N`: a marker on the first point and every N-th after it
         marked = valid
         if (abs(series%pointinterval) > 1_I4P) &
            marked = valid .and. [(mod(i1 - 1_I4P, abs(series%pointinterval)) == 0_I4P, i1 = 1_I4P, n)]
         ! gnuplot `pointnumber N`: over N placeable points, every (count-1)/(N-1)-th, the start shifted by the plot's
         ! number (plot_points)
         if (series%pointnumber > 0_I4P .and. count(valid) > series%pointnumber) then
            block
               integer(I4P) :: every  !< Interval.
               integer(I4P) :: offset !< First marked point.

               if (series%pointnumber > 1_I4P) then
                  every = (count(valid, kind=I4P) - 1_I4P) / (series%pointnumber - 1_I4P)
               else
                  every = count(valid, kind=I4P)
               endif
               every = max(every, 1_I4P)
               offset = (s - 1_I4P) * ceiling(real(every, R8P) / 6.0_R8P)
               ! as C's %, Fortran's mod takes the dividend's sign: the multiples before the offset are marked too
               marked = valid .and. [(mod(i1 - 1_I4P - offset, every) == 0_I4P, i1 = 1_I4P, n)]
            endblock
         endif
         ! gnuplot `set jitter`: the overlapping markers of `with points` spread out
         if (self%jitter_spread > 0.0_R8P .and. series%style%with == WITH_POINTS) call jitter
         ! markers are drawn whole (gnuplot `unset clip points`), those centred out of the plot area not at all
         marked = marked .and. u >= -CENTRE_TOL .and. u <= 1.0_R8P + CENTRE_TOL .and. &
                  v >= -CENTRE_TOL .and. v <= 1.0_R8P + CENTRE_TOL
         ! gnuplot `set clip points`: no marker crossing the border
         if (self%clip_points) then
            do i1 = 1_I4P, n
               if (.not. marked(i1)) cycle
               marked(i1) = inside_marker(u(i1), v(i1), 0.5_R8P * series%style%point_diameter())
            enddo
         endif
         ! gnuplot `pointinterval -N`: the line blanked under each marker (a disk of the background)
         if (series%pointinterval < 0_I4P .and. any(marked)) &
            call backend%data_dots(pack(u, marked), pack(v, marked), WINDOW_FILL, 1.2_R8P * series%style%point_diameter(), &
                                   pt=7_I4P, line_width=0.0_R8P)
         if (char_points()) then
            ! gnuplot `pt "c"`: the character centred on each point, in the point's color, as text (literal)
            block
               character(len=:), allocatable :: color !< Point color.

               backend%literal = .true.
               do i1 = 1_I4P, n
                  if (.not. marked(i1)) cycle
                  color = series%style%color
                  if (allocated(series%colors)) color = trim(series%colors(i1))
                  if (allocated(series%text_color)) color = series%text_color
                  if (color == 'none') cycle
                  call backend%data_label(u(i1), v(i1), series%style%point_char, 'middle', 0.0_R8P, color, 0.0_R8P, &
                                          0.35_R8P * font_size)
               enddo
               backend%literal = .false.
            endblock
         elseif (allocated(series%point_sizes) .or. allocated(series%point_types)) then
            ! ps variable, pt variable: each point its own size, its own type
            call sized_dots(series%style%color, marked)
         elseif (allocated(series%colors)) then
            ! lc variable: each point in its color, consecutive points of one color together
            i1 = 1_I4P
            do while (i1 <= n)
               i2 = i1
               do while (i2 < n)
                  if (series%colors(i2 + 1_I4P) /= series%colors(i1)) exit
                  i2 = i2 + 1_I4P
               enddo
               if (any(marked(i1:i2)) .and. series%colors(i1) /= 'none') &
                  call backend%data_dots(pack(u(i1:i2), marked(i1:i2)), pack(v(i1:i2), marked(i1:i2)), &
                                         trim(series%colors(i1)), series%style%point_diameter(), &
                                         pt=series%style%pointtype)
               i1 = i2 + 1_I4P
            enddo
         else
            call backend%data_dots(pack(u, marked), pack(v, marked), series%style%color, series%style%point_diameter(), &
                                   pt=series%style%pointtype)
         endif
      endif
   endassociate
   contains
      function label_angle(i) result(angle)
      !< Rotation of label `i` [deg]: its own (`rotate variable`, undefined as 0), else the series'.
      integer(I4P), intent(in) :: i     !< Label.
      real(R8P)                :: angle !< Rotation.

      angle = self%series(s)%text_rotate
      if (allocated(self%series(s)%text_rotations)) then
         if (i <= size(self%series(s)%text_rotations, kind=I4P)) then
            angle = self%series(s)%text_rotations(i)
            if (.not. ieee_is_finite(angle)) angle = 0.0_R8P
         endif
      endif
      endfunction label_angle

      function char_points() result(yes)
      !< Whether the series' points are a character (`pt "c"`).
      logical :: yes !< Character points.

      yes = .false.
      if (allocated(self%series(s)%style%point_char)) yes = len(self%series(s)%style%point_char) > 0
      endfunction char_points

      subroutine draw_run(i1, i2)
      !< The line through the run of placeable points `i1` to `i2`: straight segments, or the steps of `steps`
      !< (horizontal first), `fsteps` (vertical first), `histeps` (around the points, from and back to y = 0).
      integer(I4P), intent(in) :: i1    !< First point.
      integer(I4P), intent(in) :: i2    !< Last point.
      real(R8P), allocatable   :: pu(:) !< Vertex abscissae [unit].
      real(R8P), allocatable   :: pv(:) !< Vertex ordinates [unit].
      real(R8P)                :: v0    !< Unit ordinate of y = 0.
      integer(I4P)             :: k     !< Point counter.
      integer(I4P)             :: m     !< Points of the run.

      m = i2 - i1 + 1_I4P
      associate(series => self%series(s))
         select case (series%style%with)
         case (WITH_STEPS, WITH_FSTEPS)
            allocate(pu(2_I4P * m - 1_I4P), pv(2_I4P * m - 1_I4P))
            pu(1::2) = u(i1:i2)
            pv(1::2) = v(i1:i2)
            if (series%style%with == WITH_STEPS) then
               pu(2::2) = u(i1 + 1_I4P:i2)
               pv(2::2) = v(i1:i2 - 1_I4P)
            else
               pu(2::2) = u(i1:i2 - 1_I4P)
               pv(2::2) = v(i1 + 1_I4P:i2)
            endif
         case (WITH_HISTEPS)
            if (.not. (all(xaxis%accepts(series%xlow(i1:i2))) .and. all(xaxis%accepts(series%xhigh(i1:i2))))) &
               return
            v0 = -1.0_R8P
            if (yaxis%accepts(0.0_R8P)) v0 = yaxis%to_unit(0.0_R8P)
            allocate(pu(2_I4P * m + 2_I4P), pv(2_I4P * m + 2_I4P))
            do k = 1_I4P, m
               pu(2_I4P * k) = xaxis%to_unit(series%xlow(i1 + k - 1_I4P))
               pu(2_I4P * k + 1_I4P) = xaxis%to_unit(series%xhigh(i1 + k - 1_I4P))
               pv(2_I4P * k : 2_I4P * k + 1_I4P) = v(i1 + k - 1_I4P)
            enddo
            pu(1) = pu(2)
            pv(1) = v0
            pu(2_I4P * m + 2_I4P) = pu(2_I4P * m + 1_I4P)
            pv(2_I4P * m + 2_I4P) = v0
         case default
            pu = u(i1:i2)
            pv = v(i1:i2)
         endselect
         if (self%clip_one .and. self%clip_two) then
            call backend%data_polyline(pu, pv, series%style%color, series%style%linewidth, series%style%dasharray(self%dashes))
         else
            call clipped(pu, pv)
         endif
      endassociate
      endsubroutine draw_run

      subroutine jitter
      !< gnuplot's jitter_points: the points sorted by x then y; each point closer than the overlap criterion to the
      !< first of its group (in pixels) moved aside by (j+1)/2 spread pointsizes (0.7 characters each), alternately
      !< left and right, wrapped at the wrap; `square` also puts it on the first one's y, `vertical` moves it on y.
      integer(I4P), allocatable :: order(:) !< Valid points sorted by x, then y.
      integer(I4P), allocatable :: idx(:)   !< Valid points.
      real(R8P)                 :: w        !< Plot area width [px].
      real(R8P)                 :: h        !< Plot area height [px].
      real(R8P)                 :: gap      !< Overlap criterion [px].
      real(R8P)                 :: jit      !< Displacement [characters].
      real(R8P)                 :: u0       !< Unit abscissa of the group's first point.
      real(R8P)                 :: v0       !< Unit ordinate of the group's first point.
      integer(I4P)              :: a        !< Group start, in order.
      integer(I4P)              :: j        !< Offset in the group.
      integer(I4P)              :: p        !< Point.

      w = max(area(2) - area(1), 1.0_R8P)
      h = max(area(4) - area(3), 1.0_R8P)
      if (self%jitter_first .and. .not. yaxis%log) then
         gap = self%jitter_overlap * h / max(abs(yaxis%hi - yaxis%lo), tiny(1.0_R8P))
      else
         gap = self%jitter_overlap * font_size
      endif
      idx = pack([(p, p = 1_I4P, n)], valid)
      if (size(idx) < 2) return
      ! stable sorts: by y, then by x
      order = idx(sorted(self%series(s)%y(idx)))
      order = order(sorted(self%series(s)%x(order)))
      a = 1_I4P
      do while (a < size(order, kind=I4P))
         u0 = u(order(a))
         v0 = v(order(a))
         j = 1_I4P
         do while (a + j <= size(order, kind=I4P))
            p = order(a + j)
            if (hypot((u(p) - u0) * w, (v(p) - v0) * h) >= gap) exit
            jit = real((j + 1_I4P) / 2_I4P, R8P) * self%jitter_spread * self%series(s)%style%pointsize
            if (self%jitter_wrap > 0.0_R8P) then
               do while (jit > self%jitter_wrap)
                  jit = jit - self%jitter_wrap
               enddo
            endif
            if (modulo(j, 2_I4P) == 1_I4P) jit = -jit
            select case (self%jitter_style)
            case (2_I4P)
               v(p) = v(p) + jit * 0.7_R8P * font_size / h
            case (1_I4P)
               u(p) = u(p) + jit * 0.42_R8P * font_size / w
               v(p) = v0
            case default
               u(p) = u(p) + jit * 0.42_R8P * font_size / w
            endselect
            j = j + 1_I4P
         enddo
         a = a + j
      enddo
      endsubroutine jitter

      pure function inside_marker(pu, pv, radius) result(yes)
      !< Whether a marker of `radius` [px] at (`pu`, `pv`) [unit] lies within the plot area.
      real(R8P), intent(in) :: pu     !< Abscissa [unit].
      real(R8P), intent(in) :: pv     !< Ordinate [unit].
      real(R8P), intent(in) :: radius !< Marker radius [px].
      logical               :: yes    !< Within.
      real(R8P)             :: ru     !< Radius [unit of the width].
      real(R8P)             :: rv     !< Radius [unit of the height].

      ru = radius / max(area(2) - area(1), 1.0_R8P)
      rv = radius / max(area(4) - area(3), 1.0_R8P)
      yes = pu >= ru .and. pu <= 1.0_R8P - ru .and. pv >= rv .and. pv <= 1.0_R8P - rv
      endfunction inside_marker

      subroutine clipped(pu, pv)
      !< The polyline (`pu`, `pv`) [unit] without its segments that gnuplot's `set clip` leaves out: one end out of
      !< the plot area (`unset clip one`), both out (`unset clip two`); the rest drawn piece by piece.
      real(R8P), intent(in) :: pu(:) !< Vertex abscissae [unit].
      real(R8P), intent(in) :: pv(:) !< Vertex ordinates [unit].
      logical, allocatable  :: in(:) !< Vertex in the plot area.
      logical               :: keep  !< Segment drawn.
      integer(I4P)          :: k     !< Segment counter.
      integer(I4P)          :: first !< First vertex of the piece.

      allocate(in(size(pu)))
      do k = 1_I4P, size(pu, kind=I4P)
         in(k) = pu(k) >= -1.0e-9_R8P .and. pu(k) <= 1.0_R8P + 1.0e-9_R8P .and. pv(k) >= -1.0e-9_R8P .and. &
                 pv(k) <= 1.0_R8P + 1.0e-9_R8P
      enddo
      first = 1_I4P
      do k = 1_I4P, size(pu, kind=I4P) - 1_I4P
         if (in(k) .and. in(k + 1_I4P)) then
            keep = .true.
         elseif (in(k) .or. in(k + 1_I4P)) then
            keep = self%clip_one
         else
            keep = self%clip_two
         endif
         if (.not. keep) then
            if (k > first) call backend%data_polyline(pu(first:k), pv(first:k), self%series(s)%style%color, &
                                                      self%series(s)%style%linewidth, self%series(s)%style%dasharray(self%dashes))
            first = k + 1_I4P
         endif
      enddo
      if (size(pu, kind=I4P) > first) &
         call backend%data_polyline(pu(first:), pv(first:), self%series(s)%style%color, &
                                    self%series(s)%style%linewidth, self%series(s)%style%dasharray(self%dashes))
      endsubroutine clipped

      subroutine draw_arrows
      !< `vectors` from each placeable point to its tip; `arrows` of a length (> 0: x units, kept whatever the angle;
      !< in (-1, 0): a fraction of the plot width) and an angle [deg], as gnuplot.
      real(R8P), allocatable :: tu(:) !< Tip abscissae [unit].
      real(R8P), allocatable :: tv(:) !< Tip ordinates [unit].
      logical, allocatable   :: ok(:) !< Drawn arrows.
      real(R8P)              :: w     !< Plot width [px].
      real(R8P)              :: h     !< Plot height [px].
      real(R8P)              :: l     !< Arrow length [px].
      real(R8P)              :: a     !< Arrow angle [rad].
      integer(I4P)           :: i     !< Point counter.

      w = area(2) - area(1)
      h = area(4) - area(3)
      allocate(tu(n), tv(n), ok(n))
      tu = 0.0_R8P
      tv = 0.0_R8P
      associate(series => self%series(s))
         do i = 1_I4P, n
            ok(i) = valid(i) .and. ieee_is_finite(series%tips(1, i)) .and. ieee_is_finite(series%tips(2, i))
            if (.not. ok(i)) cycle
            if (series%style%with == WITH_VECTORS) then
               ok(i) = xaxis%accepts(series%tips(1, i)) .and. yaxis%accepts(series%tips(2, i))
               if (.not. ok(i)) cycle
               tu(i) = xaxis%to_unit(series%tips(1, i))
               tv(i) = yaxis%to_unit(series%tips(2, i))
            else
               l = series%tips(1, i)
               if (l > 0.0_R8P) then
                  l = l * w / abs(xaxis%hi - xaxis%lo)
               else
                  l = abs(l) * w
               endif
               a = series%tips(2, i) * (PI_R8 / 180.0_R8P)
               tu(i) = u(i) + l * cos(a) / w
               tv(i) = v(i) + l * sin(a) / h
            endif
         enddo
         if (allocated(series%colors) .or. allocated(series%arrow_heads)) then
            ! a color (lc variable, lc palette z) or a style (arrowstyle variable) per arrow: a path per run of alike
            ! arrows
            block
               integer(I4P) :: i1 !< First arrow of a run.
               integer(I4P) :: i2 !< Last arrow of a run.

               i1 = 1_I4P
               do while (i1 <= n)
                  if (.not. ok(i1) .or. .not. has_style(i1)) then
                     i1 = i1 + 1_I4P
                     cycle
                  endif
                  i2 = i1
                  do while (i2 < n)
                     if (.not. ok(i2 + 1_I4P) .or. .not. has_style(i2 + 1_I4P)) exit
                     if (.not. alike(i1, i2 + 1_I4P)) exit
                     i2 = i2 + 1_I4P
                  enddo
                  if (trim(arrow_color(i1)) /= 'none') then
                     if (allocated(series%arrow_heads)) then
                        call head_pixels(series%arrow_sizes(:, i1), series%arrow_systems(i1), w)
                        call backend%data_arrows(u(i1:i2), v(i1:i2), tu(i1:i2), tv(i1:i2), trim(arrow_color(i1)), &
                                                 series%arrow_widths(i1), series%arrow_heads(i1), series%arrow_filled(i1))
                     else
                        call head_pixels(series%head_size, series%head_system, w)
                        backend%head_fixed = series%head_fixed
                        call backend%data_arrows(u(i1:i2), v(i1:i2), tu(i1:i2), tv(i1:i2), trim(arrow_color(i1)), &
                                                 series%style%linewidth, series%head, series%head_filled)
                     endif
                  endif
                  i1 = i2 + 1_I4P
               enddo
            endblock
         elseif (any(ok)) then
            call head_pixels(series%head_size, series%head_system, w)
            backend%head_fixed = series%head_fixed
            call backend%data_arrows(pack(u, ok), pack(v, ok), pack(tu, ok), pack(tv, ok), series%style%color, &
                                     series%style%linewidth, series%head, series%head_filled)
         endif
         backend%head_px = 0.0_R8P
         backend%head_fixed = .false.
      endassociate
      endsubroutine draw_arrows

      function has_style(i) result(yes)
      !< Whether arrow `i` has its color and style (the per-arrow arrays may be shorter).
      integer(I4P), intent(in) :: i   !< Arrow.
      logical                  :: yes !< Drawable.

      yes = .true.
      if (allocated(self%series(s)%colors)) yes = i <= size(self%series(s)%colors, kind=I4P)
      if (allocated(self%series(s)%arrow_heads)) yes = yes .and. i <= size(self%series(s)%arrow_heads, kind=I4P)
      endfunction has_style

      function arrow_color(i) result(color)
      !< Color of arrow `i`: its own, else the series'.
      integer(I4P), intent(in)      :: i     !< Arrow.
      character(len=:), allocatable :: color !< Color.

      if (allocated(self%series(s)%colors)) then
         color = trim(self%series(s)%colors(i))
      else
         color = trim(self%series(s)%style%color)
      endif
      endfunction arrow_color

      function alike(i, j) result(yes)
      !< Whether arrows `i` and `j` share their color and style: one path.
      integer(I4P), intent(in) :: i   !< An arrow.
      integer(I4P), intent(in) :: j   !< Another arrow.
      logical                  :: yes !< Alike.

      yes = arrow_color(i) == arrow_color(j)
      if (.not. yes .or. .not. allocated(self%series(s)%arrow_heads)) return
      associate(series => self%series(s))
         yes = series%arrow_heads(i) == series%arrow_heads(j) .and. &
               (series%arrow_filled(i) .eqv. series%arrow_filled(j)) .and. &
               series%arrow_widths(i) == series%arrow_widths(j) .and. &
               all(series%arrow_sizes(:, i) == series%arrow_sizes(:, j)) .and. &
               series%arrow_systems(i) == series%arrow_systems(j)
      endassociate
      endfunction alike

      subroutine head_pixels(head_size, system, w)
      !< The backend's head size from a head length in its system (none: the default head), as `set arrow ...
      !< size`.
      real(R8P),        intent(in) :: head_size(2) !< Length and angle [deg].
      character(len=*), intent(in) :: system       !< System of the length.
      real(R8P),        intent(in) :: w            !< Plot width [px].

      backend%head_px = 0.0_R8P
      if (head_size(1) <= 0.0_R8P) return
      select case (trim(system))
      case ('graph')
         backend%head_px(1) = head_size(1) * w
      case ('screen')
         backend%head_px(1) = head_size(1) * self%canvas(1)
      case ('character')
         backend%head_px(1) = head_size(1) * 0.6_R8P * font_size
      case default
         if (xaxis%log) then
            backend%head_px(1) = abs(head_size(1) / (log10(xaxis%hi) - log10(xaxis%lo))) * w
         else
            backend%head_px(1) = abs(head_size(1) / (xaxis%hi - xaxis%lo)) * w
         endif
      endselect
      backend%head_px(2) = head_size(2)
      endsubroutine head_pixels

      subroutine draw_ellipses
      !< An ellipse per placeable point, as gnuplot `units xy`: the major diameter in x units and the minor one in y units
      !< (`units xx`, `yy`: both in x, or y, units),
      !< converted to pixels, then rotated by its angle on the page; with no diameters, the default 5% x 3% of the plot
      !< area. (On log axes the diameters are taken at the centre.)
      real(R8P)    :: t(65)  !< Vertex parameters [rad].
      real(R8P)    :: ex(65) !< Vertex abscissae.
      real(R8P)    :: ey(65) !< Vertex ordinates.
      real(R8P)    :: phi    !< Angle [rad].
      real(R8P)    :: a      !< Semi-major axis [px].
      real(R8P)    :: b      !< Semi-minor axis [px].
      real(R8P)    :: w      !< Plot width [px].
      real(R8P)    :: h      !< Plot height [px].
      integer(I4P) :: k      !< Vertex counter.
      integer(I4P) :: i      !< Point counter.

      t = [(2.0_R8P * PI_R8 * real(k, R8P) / 64.0_R8P, k = 0_I4P, 64_I4P)]
      w = area(2) - area(1)
      h = area(4) - area(3)
      associate(series => self%series(s))
         do i = 1_I4P, n
            if (.not. valid(i)) cycle
            phi = series%shape(3, i) * (PI_R8 / 180.0_R8P)
            if (ieee_is_finite(series%shape(1, i))) then
               ! semi-axes in pixels: the unit extents of the diameters about the centre
               ! gnuplot `units xy` (the default), `xx` or `yy`: the axis of each diameter
               select case (series%ellipse_units)
               case ('xx')
                  if (.not. (xaxis%accepts(series%x(i) + 0.5_R8P * series%shape(1, i)) .and. &
                             xaxis%accepts(series%x(i) + 0.5_R8P * series%shape(2, i)))) cycle
                  a = abs(xaxis%to_unit(series%x(i) + 0.5_R8P * series%shape(1, i)) - u(i)) * w
                  b = abs(xaxis%to_unit(series%x(i) + 0.5_R8P * series%shape(2, i)) - u(i)) * w
               case ('yy')
                  if (.not. (yaxis%accepts(series%y(i) + 0.5_R8P * series%shape(1, i)) .and. &
                             yaxis%accepts(series%y(i) + 0.5_R8P * series%shape(2, i)))) cycle
                  a = abs(yaxis%to_unit(series%y(i) + 0.5_R8P * series%shape(1, i)) - v(i)) * h
                  b = abs(yaxis%to_unit(series%y(i) + 0.5_R8P * series%shape(2, i)) - v(i)) * h
               case default
                  if (.not. (xaxis%accepts(series%x(i) + 0.5_R8P * series%shape(1, i)) .and. &
                             yaxis%accepts(series%y(i) + 0.5_R8P * series%shape(2, i)))) cycle
                  a = abs(xaxis%to_unit(series%x(i) + 0.5_R8P * series%shape(1, i)) - u(i)) * w
                  b = abs(yaxis%to_unit(series%y(i) + 0.5_R8P * series%shape(2, i)) - v(i)) * h
               endselect
            else
               a = 0.025_R8P * w
               b = 0.015_R8P * h
            endif
            ex = u(i) + (a * cos(t) * cos(phi) - b * sin(t) * sin(phi)) / w
            ey = v(i) + (a * cos(t) * sin(phi) + b * sin(t) * cos(phi)) / h
            call shape_polygon(i, ex, ey)
         enddo
      endassociate
      endsubroutine draw_ellipses

      subroutine draw_polygons
      !< `polygons` and `sectors`: each run of placeable points (blocks of the data, or the vertices of a sector) a
      !< closed polygon in the fill style (its first point's color with `lc variable`); sectors `units xx` (`yy`): their
      !< offsets from their centre along y (x) at the x (y) axis scale, round on the page (gnuplot's).
      integer(I4P)       :: i1  !< First point of a run.
      integer(I4P)       :: i2  !< Last point of a run.
      type(style_object) :: row !< Style of a polygon.
      real(R8P)          :: k   !< Page length of a y unit per x unit.
      integer(I4P)       :: j   !< Vertex counter.

      associate(series => self%series(s))
         if (series%style%with == WITH_SECTORS .and. series%ellipse_units /= 'xy' .and. &
             allocated(series%vertex_centres)) then
            if (size(series%vertex_centres, 2) == n .and. xaxis%hi /= xaxis%lo .and. yaxis%hi /= yaxis%lo) then
               ! pixels per x unit over pixels per y unit
               k = ((area(2) - area(1)) / abs(xaxis%hi - xaxis%lo)) / ((area(4) - area(3)) / abs(yaxis%hi - yaxis%lo))
               do j = 1_I4P, n
                  if (.not. valid(j)) cycle
                  if (series%ellipse_units == 'xx') then
                     v(j) = yaxis%to_unit(series%vertex_centres(2, j) + (series%y(j) - series%vertex_centres(2, j)) * k)
                  else
                     u(j) = xaxis%to_unit(series%vertex_centres(1, j) + (series%x(j) - series%vertex_centres(1, j)) / k)
                  endif
               enddo
            endif
         endif
         ! the cells of a polar gridded surface with crisp edges, no seams between them, as gnuplot's svg
         if (series%crisp) call backend%begin_group('fs-crisp')
         i1 = 1_I4P
         do while (i1 <= n)
            if (.not. valid(i1)) then
               i1 = i1 + 1_I4P
               cycle
            endif
            i2 = i1
            do while (i2 < n)
               if (.not. valid(i2 + 1_I4P)) exit
               i2 = i2 + 1_I4P
            enddo
            row = series%style
            if (allocated(series%colors)) then
               if (size(series%colors) >= i1) row%color = trim(series%colors(i1))
            endif
            if (i2 > i1 + 1_I4P) call backend%data_polygon(u(i1:i2), v(i1:i2), row%fill_color(), row%density, &
                                                         row%stroke_color(), row%linewidth)
            i1 = i2 + 1_I4P
         enddo
         if (series%crisp) call backend%end_group
      endassociate
      endsubroutine draw_polygons

      subroutine sized_dots(color, mask)
      !< The markers of the points of `mask`, each its own size (gnuplot `ps variable`), in `color` (`lc variable`:
      !< each its own).
      character(len=*), intent(in) :: color   !< Marker color.
      logical,          intent(in) :: mask(:) !< Points marked.
      integer(I4P)                 :: i       !< Point counter.

      associate(series => self%series(s))
         do i = 1_I4P, n
            if (.not. mask(i)) cycle
            if (.not. point_size(i) > 0.0_R8P) cycle
            if (allocated(series%colors)) then
               if (i <= size(series%colors, kind=I4P)) then
                  if (series%colors(i) == 'none') cycle
                  call backend%data_dots(u(i:i), v(i:i), trim(series%colors(i)), point_size(i), pt=point_type(i))
                  cycle
               endif
            endif
            call backend%data_dots(u(i:i), v(i:i), color, point_size(i), pt=point_type(i))
         enddo
      endassociate
      endsubroutine sized_dots

      function point_type(i) result(pt)
      !< Type of point `i`: its `pt variable` type (0 a dot), else the style's.
      integer(I4P), intent(in) :: i  !< Point.
      integer(I4P)             :: pt !< Type.

      pt = self%series(s)%style%pointtype
      if (.not. allocated(self%series(s)%point_types)) return
      if (i > size(self%series(s)%point_types, kind=I4P)) return
      pt = self%series(s)%point_types(i)
      endfunction point_type

      function point_size(i) result(diameter)
      !< Marker width of point `i` [px]: its `ps variable` size, else the style's.
      integer(I4P), intent(in) :: i        !< Point.
      real(R8P)                :: diameter !< Width.
      type(style_object)       :: one      !< The style at that size.

      diameter = self%series(s)%style%point_diameter()
      if (.not. allocated(self%series(s)%point_sizes)) return
      if (i > size(self%series(s)%point_sizes, kind=I4P)) return
      one = self%series(s)%style
      one%pointsize = self%series(s)%point_sizes(i)
      diameter = 0.0_R8P
      if (ieee_is_finite(one%pointsize)) diameter = one%point_diameter()
      endfunction point_size

      subroutine draw_labels
      !< The text of each placeable point at it, moved by the offset [characters]; its point marked if so set.
      character(len=:), allocatable :: color !< Text color.
      integer(I4P)                  :: i     !< Point counter.

      associate(series => self%series(s))
         ! the points in the item's lc, black without one (gnuplot), each its own size and type with `ps variable` and
         ! `pt variable`
         color = FRAME_COLOR
         if (allocated(series%point_color)) color = series%point_color
         if (series%text_point .and. any(valid)) then
            if (allocated(series%point_sizes) .or. allocated(series%point_types)) then
               call sized_dots(color, valid)
            else
               call backend%data_dots(pack(u, valid), pack(v, valid), color, series%style%point_diameter(), &
                                      pt=series%style%pointtype)
            endif
         endif
         ! `hypertext`: each text shown on mouse-over of its point, none drawn
         if (series%hypertext) then
            do i = 1_I4P, n
               if (.not. valid(i)) cycle
               if (len_trim(series%texts(i)) == 0) cycle
               call backend%hover(u(i), v(i), trim(series%texts(i)), point_size(i))
            enddo
            return
         endif
         color = FRAME_COLOR
         if (allocated(series%text_color)) color = series%text_color
         ! `boxed`: each text on the background (gnuplot's svg textbox); `font`: in its font
         backend%boxed = series%text_boxed
         backend%font = series%font
         do i = 1_I4P, n
            if (.not. valid(i)) cycle
            if (len_trim(series%texts(i)) == 0) cycle
            ! tc variable: each label in its point's color
            if (allocated(series%colors)) then
               if (i <= size(series%colors, kind=I4P)) then
                  if (series%colors(i) == 'none') cycle
                  call data_label_lines(backend, u(i), v(i), trim(series%texts(i)), trim(series%text_anchor), &
                                        label_angle(i), trim(series%colors(i)), &
                                        series%text_offset(1) * CHAR_WIDTH * font_size, &
                                        -series%text_offset(2) * CHAR_HEIGHT * font_size + 0.35_R8P * font_size, &
                                        element_px(backend, series%font, font_size))
                  cycle
               endif
            endif
            call data_label_lines(backend, u(i), v(i), trim(series%texts(i)), trim(series%text_anchor), &
                                  label_angle(i), color, series%text_offset(1) * CHAR_WIDTH * font_size, &
                                  -series%text_offset(2) * CHAR_HEIGHT * font_size + 0.35_R8P * font_size, &
                                  element_px(backend, series%font, font_size))
         enddo
         backend%boxed = .false.
         backend%font = font_object()
      endassociate
      endsubroutine draw_labels

      subroutine draw_box_bars
      !< The y error bars of `boxerrorbars`, at the box centres.
      real(R8P), allocatable :: low(:)  !< Bar starts.
      real(R8P), allocatable :: high(:) !< Bar ends.

      ! local copies: gfortran 16 debug builds misread sections of components reached through the class dummy
      associate(series => self%series(s))
         low = series%bounds(1, :)
         high = series%bounds(2, :)
      endassociate
      call draw_bars(low, high, yaxis, .true.)
      endsubroutine draw_box_bars

      subroutine draw_rectangles
      !< `boxxyerror`: a rectangle from xlow to xhigh, ylow to yhigh per placeable point, in the fill style (its point's
      !< color with `lc variable`).
      integer(I4P)       :: i   !< Point counter.
      type(style_object) :: row !< Style of a rectangle.

      associate(series => self%series(s))
         do i = 1_I4P, n
            if (.not. valid(i)) cycle
            if (.not. (xaxis%accepts(series%xlow(i)) .and. xaxis%accepts(series%xhigh(i)) .and. &
                       yaxis%accepts(series%ylow(i)) .and. yaxis%accepts(series%yhigh(i)))) cycle
            row = series%style
            if (allocated(series%colors)) then
               if (size(series%colors) >= i) row%color = trim(series%colors(i))
            endif
            call backend%data_polygon(xaxis%to_unit([series%xlow(i), series%xhigh(i), series%xhigh(i), &
                                                          series%xlow(i)]), &
                                      yaxis%to_unit([series%ylow(i), series%ylow(i), series%yhigh(i), series%yhigh(i)]), &
                                      row%fill_color(), row%density, row%stroke_color(), row%linewidth)
         enddo
      endassociate
      endsubroutine draw_rectangles

      subroutine draw_candles
      !< `candlesticks` (and `boxplot` boxes): a box between the two `bounds` (open and close, the quartiles), whiskers
      !< from it to the low and high values (`ylow`, `yhigh`, swapped if reversed); its width from the box edges, else
      !< CAP_LENGTH pixels. With an empty fill, a candlestick whose close is below its open is filled, as gnuplot.
      !< Boxplots add capped whiskers, the median line and the outliers. `financebars` (and boxplots so styled): a line
      !< from low to high, a tick on the left at the open, one on the right at the close.
      real(R8P)                     :: ul      !< Box left [unit].
      real(R8P)                     :: ur      !< Box right [unit].
      real(R8P)                     :: b(2)    !< Box ends [unit].
      real(R8P)                     :: wv(2)   !< Whisker ends [unit].
      real(R8P)                     :: tick    !< Finance bar tick length [unit].
      real(R8P)                     :: c       !< Crossbar half width [unit].
      real(R8P)                     :: mw      !< Median line width [px].
      real(R8P)                     :: density !< Box fill opacity.
      character(len=:), allocatable :: fill    !< Box fill color.
      character(len=:), allocatable :: line_color !< Whisker and median color of a boxplot.
      logical                       :: finance !< Drawn as a finance bar.
      type(style_object)            :: row     !< Style of a candle (its color with `lc variable`).
      integer(I4P)                  :: i       !< Point counter.

      tick = 0.5_R8P * self%errorbar_size * CAP_LENGTH / (area(2) - area(1))
      associate(series => self%series(s))
         finance = series%style%with == WITH_FINANCEBARS .or. &
                   (series%style%with == WITH_BOXPLOT .and. self%boxplot%financebars)
         do i = 1_I4P, n
            if (.not. valid(i)) cycle
            ! `lc variable`: the candle in its point's color
            row = series%style
            if (allocated(series%colors)) then
               if (size(series%colors) >= i) row%color = trim(series%colors(i))
            endif
            if (.not. (yaxis%accepts(series%bounds(1, i)) .and. yaxis%accepts(series%bounds(2, i)) .and. &
                       yaxis%accepts(series%ylow(i)) .and. yaxis%accepts(series%yhigh(i)))) cycle
            b = yaxis%to_unit(series%bounds(:, i))
            wv = yaxis%to_unit([min(series%ylow(i), series%yhigh(i)), max(series%ylow(i), series%yhigh(i))])
            if (finance) then
               call backend%data_polyline([u(i), u(i)], wv, row%color, row%linewidth, '')
               call backend%data_polyline([u(i) - tick, u(i)], [b(1), b(1)], row%color, &
                                          row%linewidth, '')
               call backend%data_polyline([u(i), u(i) + tick], [b(2), b(2)], row%color, &
                                          row%linewidth, '')
               if (row%with == WITH_BOXPLOT) &
                  call backend%data_polyline([u(i) - tick, u(i) + tick], [v(i), v(i)], row%color, &
                                             row%linewidth, '')
               cycle
            endif
            if (row%with == WITH_BOXPLOT) then
               ! the box: the middle third of the autoscale extent
               ul = xaxis%to_unit(series%x(i) - (series%x(i) - series%xlow(i)) / 3.0_R8P)
               ur = xaxis%to_unit(series%x(i) + (series%xhigh(i) - series%x(i)) / 3.0_R8P)
            elseif (allocated(series%xlow)) then
               if (.not. (xaxis%accepts(series%xlow(i)) .and. xaxis%accepts(series%xhigh(i)))) cycle
               ul = xaxis%to_unit(series%xlow(i))
               ur = xaxis%to_unit(series%xhigh(i))
            else
               ul = u(i) - tick
               ur = u(i) + tick
            endif
            fill = row%fill_color()
            density = row%density
            if (row%with == WITH_CANDLESTICKS .and. row%fill == FILL_EMPTY .and. &
                series%bounds(2, i) < series%bounds(1, i)) then
               fill = row%color
               density = 1.0_R8P
            endif
            call backend%data_polygon([ul, ur, ur, ul], [b(1), b(1), b(2), b(2)], fill, density, &
                                      row%stroke_color(), row%linewidth)
            if (row%with == WITH_BOXPLOT) then
               ! capped whiskers and the median in the border color with a border, else the line color, as gnuplot's
               ! boxplots (`set style fill solid border -1`: black)
               line_color = row%color
               if (row%border) line_color = row%stroke_color()
               call backend%data_bars([u(i), u(i)], [minval(b), maxval(b)], [u(i), u(i)], wv, line_color, &
                                      row%linewidth, self%errorbar_size * CAP_LENGTH, .true.)
               mw = self%boxplot%median_width
               if (mw < 0.0_R8P) mw = row%linewidth
               if (mw > 0.0_R8P) call backend%data_polyline([ul, ur], [v(i), v(i)], line_color, mw, '')
            else
               call backend%data_polyline([u(i), u(i)], [minval(b), wv(1)], row%color, &
                                          row%linewidth, '')
               call backend%data_polyline([u(i), u(i)], [maxval(b), wv(2)], row%color, &
                                          row%linewidth, '')
               if (series%whiskerbars > 0.0_R8P) then
                  c = 0.5_R8P * series%whiskerbars * (ur - ul)
                  call backend%data_polyline([u(i) - c, u(i) + c], [wv(1), wv(1)], row%color, &
                                             row%linewidth, '')
                  call backend%data_polyline([u(i) - c, u(i) + c], [wv(2), wv(2)], row%color, &
                                             row%linewidth, '')
               endif
            endif
         enddo
         if (series%style%with == WITH_BOXPLOT .and. allocated(series%outliers)) call draw_outliers
      endassociate
      endsubroutine draw_candles

      subroutine draw_outliers
      !< The outliers of a boxplot, in the boxplot point type.
      real(R8P), allocatable :: ox(:) !< Outlier abscissae.
      real(R8P), allocatable :: oy(:) !< Outlier ordinates.
      logical, allocatable   :: ok(:) !< Placeable outliers.

      associate(series => self%series(s))
         ox = series%outliers(1, :)
         oy = series%outliers(2, :)
      endassociate
      ok = xaxis%accepts(ox) .and. yaxis%accepts(oy)
      if (.not. any(ok)) return
      associate(series => self%series(s))
         call backend%data_dots(xaxis%to_unit(pack(ox, ok)), yaxis%to_unit(pack(oy, ok)), series%style%color, &
                                series%style%point_diameter(), pt=self%boxplot%pointtype)
      endassociate
      endsubroutine draw_outliers

      subroutine draw_fillsteps
      !< `fillsteps`: between two consecutive placeable points, the box from the baseline (y = 0 within the y range, the
      !< bottom of a log axis) to the first value, as gnuplot's plot_steps, a run of them one polygon (no seam between
      !< the boxes); with an empty fill the steps themselves.
      real(R8P)                     :: v0    !< Unit ordinate of the baseline.
      real(R8P), allocatable        :: pu(:) !< Polygon abscissae [unit].
      real(R8P), allocatable        :: pv(:) !< Polygon ordinates [unit].
      character(len=:), allocatable :: fill  !< Fill color.
      integer(I4P)                  :: i     !< Point counter.
      integer(I4P)                  :: i1    !< First point of a run.
      integer(I4P)                  :: i2    !< Last point of a run.
      integer(I4P)                  :: k     !< Vertex counter.

      associate(series => self%series(s))
         fill = series%style%fill_color()
         if (yaxis%log) then
            v0 = 0.0_R8P
         else
            v0 = min(1.0_R8P, max(0.0_R8P, yaxis%to_unit(0.0_R8P)))
         endif
         i1 = 1_I4P
         do while (i1 <= n)
            if (.not. valid(i1)) then
               i1 = i1 + 1_I4P
               cycle
            endif
            i2 = i1
            do while (i2 < n)
               if (.not. valid(i2 + 1_I4P)) exit
               i2 = i2 + 1_I4P
            enddo
            if (i2 > i1) then
               if (fill == 'none') then
                  do i = i1 + 1_I4P, i2
                     call backend%data_polyline([u(i - 1_I4P), u(i), u(i)], [v(i - 1_I4P), v(i - 1_I4P), v(i)], &
                                                series%style%color, series%style%linewidth, series%style%dasharray(self%dashes))
                  enddo
               else
                  ! the baseline under the first point, the steps, the baseline under the last point
                  allocate(pu(2_I4P * (i2 - i1) + 2_I4P), pv(2_I4P * (i2 - i1) + 2_I4P))
                  pu(1) = u(i1)
                  pv(1) = v0
                  k = 1_I4P
                  do i = i1, i2 - 1_I4P
                     pu(k + 1_I4P:k + 2_I4P) = [u(i), u(i + 1_I4P)]
                     pv(k + 1_I4P:k + 2_I4P) = [v(i), v(i)]
                     k = k + 2_I4P
                  enddo
                  pu(k + 1_I4P) = u(i2)
                  pv(k + 1_I4P) = v0
                  call backend%data_polygon(pu, pv, fill, series%style%density, 'none', 0.0_R8P)
                  deallocate(pu, pv)
               endif
            endif
            i1 = i2 + 1_I4P
         enddo
      endassociate
      endsubroutine draw_fillsteps

      subroutine draw_impulses
      !< A segment from y = 0 (the axis bottom on a log axis) to each placeable point.
      real(R8P)    :: v0 !< Unit ordinate of y = 0.
      integer(I4P) :: i  !< Point counter.

      real(R8P)    :: u0 !< Unit abscissa of the foot (the pole on a polar panel).

      v0 = -1.0_R8P
      if (yaxis%accepts(0.0_R8P)) v0 = yaxis%to_unit(0.0_R8P)
      associate(series => self%series(s))
         do i = 1_I4P, n
            if (.not. valid(i)) cycle
            ! on a polar panel, from the pole, as gnuplot
            u0 = u(i)
            if (self%polar) u0 = xaxis%to_unit(0.0_R8P)
            if (allocated(series%colors)) then
               if (series%colors(i) == 'none') cycle
               call backend%data_polyline([u0, u(i)], [v0, v(i)], trim(series%colors(i)), series%style%linewidth, &
                                          series%style%dasharray(self%dashes))
            else
               call backend%data_polyline([u0, u(i)], [v0, v(i)], series%style%color, series%style%linewidth, &
                                          series%style%dasharray(self%dashes))
            endif
         enddo
      endassociate
      endsubroutine draw_impulses

      subroutine draw_boxes
      !< One polygon per placeable box, from its baseline (0, or the axis bottom on a log axis) to its value; with
      !< `segments N`, the column of N cells over the y range, the ones the box covers at least half lit, the others
      !< ghosts.
      real(R8P) :: v0 !< Unit ordinate of the baseline.
      integer(I4P) :: i !< Box counter.

      associate(series => self%series(s))
         do i = 1_I4P, n
            if (.not. valid(i)) cycle
            if (.not. (xaxis%accepts(series%xlow(i)) .and. xaxis%accepts(series%xhigh(i)))) cycle
            v0 = -1.0_R8P
            if (yaxis%accepts(series%ylow(i))) v0 = yaxis%to_unit(series%ylow(i))
            if (series%style%segments > 0_I4P) then
               call draw_cells(xaxis%to_unit(series%xlow(i)), xaxis%to_unit(series%xhigh(i)), v0, v(i))
               cycle
            endif
            if (allocated(series%colors)) then
               ! a color per box (the rows of a column stack)
               block
                  type(style_object) :: row !< Style of the box.

                  row = series%style
                  row%color = trim(series%colors(i))
                  call backend%data_polygon([xaxis%to_unit(series%xlow(i)), xaxis%to_unit(series%xhigh(i)), &
                                             xaxis%to_unit(series%xhigh(i)), xaxis%to_unit(series%xlow(i))], &
                                            [v0, v0, v(i), v(i)], row%fill_color(), row%density, row%stroke_color(), &
                                            row%linewidth)
               endblock
               cycle
            endif
            call backend%data_polygon([xaxis%to_unit(series%xlow(i)), xaxis%to_unit(series%xhigh(i)), &
                                       xaxis%to_unit(series%xhigh(i)), xaxis%to_unit(series%xlow(i))], &
                                      [v0, v0, v(i), v(i)], series%style%fill_color(), series%style%density, &
                                      series%style%stroke_color(), series%style%linewidth)
         enddo
      endassociate
      endsubroutine draw_boxes

      subroutine draw_histogram_bars
      !< The error bars of `errorbars` histograms (their `bounds`), at the bar centres, in the series color (or the
      !< border color of the fill), `histogram_lw` wide if set.
      real(R8P), allocatable :: low(:)    !< Bar starts.
      real(R8P), allocatable :: high(:)   !< Bar ends.
      real(R8P), allocatable :: centre(:) !< Unit bar centres.
      logical, allocatable   :: ok(:)     !< Drawn bars.
      real(R8P)              :: width     !< Line width [px].

      associate(series => self%series(s))
         low = series%bounds(1, :)
         high = series%bounds(2, :)
         ok = valid .and. yaxis%accepts(low) .and. yaxis%accepts(high) .and. xaxis%accepts(series%xlow) .and. &
              xaxis%accepts(series%xhigh)
         if (.not. any(ok)) return
         centre = xaxis%to_unit(0.5_R8P * (pack(series%xlow, ok) + pack(series%xhigh, ok)))
         width = series%style%linewidth
         if (self%histogram_lw > 0.0_R8P) width = self%histogram_lw
         if (self%errorbar_lw > 0.0_R8P) width = self%errorbar_lw
         if (allocated(self%errorbar_color)) then
            call backend%data_bars(centre, yaxis%to_unit(pack(low, ok)), centre, yaxis%to_unit(pack(high, ok)), &
                                   self%errorbar_color, width, self%errorbar_size * CAP_LENGTH, .true.)
         elseif (series%style%stroke_color() == 'none') then
            call backend%data_bars(centre, yaxis%to_unit(pack(low, ok)), centre, yaxis%to_unit(pack(high, ok)), &
                                   series%style%color, width, self%errorbar_size * CAP_LENGTH, .true.)
         else
            call backend%data_bars(centre, yaxis%to_unit(pack(low, ok)), centre, yaxis%to_unit(pack(high, ok)), &
                                   series%style%stroke_color(), width, self%errorbar_size * CAP_LENGTH, .true.)
         endif
      endassociate
      endsubroutine draw_histogram_bars

      subroutine draw_circles
      !< Each placeable point a circle (or a wedge with its angles) round on the page: its radius in x units converted
      !< to pixels, then the outline back to the unit square of the plot area.
      real(R8P), allocatable :: px(:) !< Outline abscissae [px from the centre].
      real(R8P), allocatable :: py(:) !< Outline ordinates [px from the centre, upward].
      real(R8P)              :: r     !< Radius [px].
      real(R8P)              :: w     !< Plot area width [px].
      real(R8P)              :: h     !< Plot area height [px].
      integer(I4P)           :: i     !< Point counter.

      w = area(2) - area(1)
      h = area(4) - area(3)
      associate(series => self%series(s))
         do i = 1_I4P, n
            if (.not. valid(i)) cycle
            r = 0.02_R8P * w
            if (ieee_is_finite(series%radius(i))) then
               if (.not. xaxis%accepts(series%x(i) + series%radius(i))) cycle
               r = abs(xaxis%to_unit(series%x(i) + series%radius(i)) - u(i)) * w
            endif
            if (allocated(series%arcs)) then
               call outline(r, 0.0_R8P, series%arcs(1, i), series%arcs(2, i), px, py)
            else
               call outline(r, 0.0_R8P, 0.0_R8P, 360.0_R8P, px, py)
            endif
            call shape_polygon(i, u(i) + px / w, v(i) + py / h)
         enddo
      endassociate
      endsubroutine draw_circles

      subroutine shape_polygon(i, pu, pv)
      !< The polygon (`pu`, `pv`) [unit] of point `i`: in the series style, or in the point's color (`lc variable`).
      integer(I4P), intent(in) :: i     !< Point.
      real(R8P),    intent(in) :: pu(:) !< Abscissae [unit].
      real(R8P),    intent(in) :: pv(:) !< Ordinates [unit].
      type(style_object)       :: row   !< Style of the point.

      row = self%series(s)%style
      if (allocated(self%series(s)%colors)) then
         if (self%series(s)%colors(i) == 'none') return
         row%color = trim(self%series(s)%colors(i))
      endif
      call backend%data_polygon(pu, pv, row%fill_color(), row%density, row%stroke_color(), row%linewidth)
      endsubroutine shape_polygon

      subroutine draw_image
      !< The image pixels in the palette colors over the color axis, undefined values transparent; reversed axes flip it.
      integer(I4P), allocatable :: rgba(:,:,:) !< Pixels, rows top to bottom.
      real(R8P)                 :: u(2)        !< Unit abscissae of the left and right edges.
      real(R8P)                 :: w(2)        !< Unit ordinates of the bottom and top edges.
      integer(I4P)              :: i           !< Column counter.
      integer(I4P)              :: j           !< Row counter.
      integer(I4P)              :: ii          !< Pixel column.
      integer(I4P)              :: jj          !< Pixel row, top to bottom.

      associate(series => self%series(s))
         if (.not. (all(xaxis%accepts(series%x)) .and. all(yaxis%accepts(series%y)))) return
         u = xaxis%to_unit(series%x)
         w = yaxis%to_unit(series%y)
         allocate(rgba(4, size(series%grid, 1), size(series%grid, 2)))
         do j = 1_I4P, size(series%grid, 2, kind=I4P)
            do i = 1_I4P, size(series%grid, 1, kind=I4P)
               ii = i
               if (u(1) > u(2)) ii = size(series%grid, 1, kind=I4P) - i + 1_I4P
               jj = size(series%grid, 2, kind=I4P) - j + 1_I4P
               if (w(1) > w(2)) jj = j
               if (allocated(series%channels)) then
                  ! RGB colors, an undefined channel making the pixel transparent
                  if (all(ieee_is_finite(series%channels(:, i, j)))) then
                     rgba(:, ii, jj) = nint(min(255.0_R8P, max(0.0_R8P, series%channels(:, i, j))), I4P)
                  else
                     rgba(:, ii, jj) = 0_I4P
                  endif
               else
                  rgba(:, ii, jj) = pixel(series%grid(i, j))
               endif
            enddo
         enddo
         if (series%masked) then
            ! `mask`: a pixel whose corner (its far one along the grid, gnuplot's p_corners[0]) lies in no mask polygon
            ! is transparent
            block
               real(R8P), allocatable :: mx(:) !< Mask polygons abscissae.
               real(R8P), allocatable :: my(:) !< Mask polygons ordinates.
               real(R8P)              :: cx    !< Pixel corner abscissa.
               real(R8P)              :: cy    !< Pixel corner ordinate.

               call self%mask_polygons(mx, my)
               do j = 1_I4P, size(series%grid, 2, kind=I4P)
                  cy = series%y(1) + (series%y(2) - series%y(1)) * real(j, R8P) / &
                       real(size(series%grid, 2, kind=I4P), R8P)
                  do i = 1_I4P, size(series%grid, 1, kind=I4P)
                     cx = series%x(1) + (series%x(2) - series%x(1)) * real(i, R8P) / &
                          real(size(series%grid, 1, kind=I4P), R8P)
                     if (.not. masked(cx, cy, mx, my)) cycle
                     ii = i
                     if (u(1) > u(2)) ii = size(series%grid, 1, kind=I4P) - i + 1_I4P
                     jj = size(series%grid, 2, kind=I4P) - j + 1_I4P
                     if (w(1) > w(2)) jj = j
                     rgba(:, ii, jj) = 0_I4P
                  enddo
               enddo
            endblock
         endif
         if (allocated(xaxis%map_x) .or. allocated(yaxis%map_x)) then
            ! a nonlinear axis (`set nonlinear`): each pixel a rectangle of mapped edges, as gnuplot's `pixels`
            block
               real(R8P)        :: xe(2)  !< Pixel edges [data].
               real(R8P)        :: ye(2)  !< Pixel edges [data].
               real(R8P)        :: pu(4)  !< Corners [unit].
               real(R8P)        :: pv(4)  !< Corners [unit].
               character(len=7) :: color  !< Pixel color.
               integer(I4P)     :: c(4)   !< Its RGBA.
               integer(I4P)     :: nx, ny !< Pixels.

               nx = size(series%grid, 1, kind=I4P)
               ny = size(series%grid, 2, kind=I4P)
               do j = 1_I4P, ny
                  ye = series%y(1) + (series%y(2) - series%y(1)) * real([j - 1_I4P, j], R8P) / real(ny, R8P)
                  do i = 1_I4P, nx
                     xe = series%x(1) + (series%x(2) - series%x(1)) * real([i - 1_I4P, i], R8P) / real(nx, R8P)
                     ii = i
                     if (u(1) > u(2)) ii = nx - i + 1_I4P
                     jj = ny - j + 1_I4P
                     if (w(1) > w(2)) jj = j
                     c = rgba(:, ii, jj)
                     if (c(4) == 0_I4P) cycle
                     pu = xaxis%to_unit([xe(1), xe(2), xe(2), xe(1)])
                     pv = yaxis%to_unit([ye(1), ye(1), ye(2), ye(2)])
                     if (.not. all(ieee_is_finite(pu)) .or. .not. all(ieee_is_finite(pv))) cycle
                     write(color, '("#",3Z2.2)') c(1:3)
                     ! stroked in its own color: no seam between the pixels (gnuplot's crisp edges)
                     call backend%data_polygon(pu, pv, color, real(c(4), R8P) / 255.0_R8P, color, 0.5_R8P)
                  enddo
               enddo
            endblock
         else
            backend%smooth_images = series%smooth_image
            call backend%data_image(minval(u), minval(w), maxval(u), maxval(w), rgba)
            backend%smooth_images = .false.
         endif
      endassociate
      endsubroutine draw_image

      function pixel(value) result(c)
      !< RGBA of `value` in the palette over the color axis: an infinity at the palette's end, NaN transparent.
      real(R8P), intent(in) :: value !< Value.
      integer(I4P)          :: c(4)  !< Pixel.
      type(palette_object)  :: p     !< Effective palette.

      c = 0_I4P
      if (ieee_is_nan(value)) return
      p = effective_palette(self%palette, backend%theme%name)
      if (.not. ieee_is_finite(value)) then
         ! an infinity: the end of the palette at its side, as gnuplot's cb2gray clamps it to the color range
         c(1:3) = p%rgb(merge(1.0_R8P, 0.0_R8P, (value > 0.0_R8P) .eqv. (self%cbaxis%lo < self%cbaxis%hi)))
      elseif (self%cbaxis%log .and. value <= 0.0_R8P) then
         ! no logarithm: the low end of the color axis, as gnuplot
         c(1:3) = p%rgb(merge(0.0_R8P, 1.0_R8P, self%cbaxis%lo < self%cbaxis%hi))
      else
         c(1:3) = p%rgb(self%cbaxis%to_unit(value))
      endif
      c(4) = 255_I4P
      endfunction pixel

      subroutine draw_cells(u1, u2, v0, v1)
      !< The cells of a segmented column between `u1` and `u2`: N cells over the unit height, each inset by an eighth of
      !< its height top and bottom and a tenth of the column on each side (touching boxes stay apart columns); lit when
      !< the box from `v0` to `v1` covers at least half of it, else a ghost.
      real(R8P), intent(in) :: u1   !< Column left [unit].
      real(R8P), intent(in) :: u2   !< Column right [unit].
      real(R8P), intent(in) :: v0   !< Box base [unit].
      real(R8P), intent(in) :: v1   !< Box top [unit].
      real(R8P)             :: h    !< Cell height [unit].
      real(R8P)             :: c0   !< Cell bottom [unit].
      real(R8P)             :: c1   !< Cell top [unit].
      real(R8P)             :: inset !< Cell inset, top and bottom [unit].
      real(R8P)             :: a    !< Cell left [unit].
      real(R8P)             :: b    !< Cell right [unit].
      integer(I4P)          :: c    !< Cell counter.

      associate(series => self%series(s))
         h = 1.0_R8P / real(series%style%segments, R8P)
         inset = 0.125_R8P * h
         a = u1 + 0.1_R8P * (u2 - u1)
         b = u2 - 0.1_R8P * (u2 - u1)
         do c = 0_I4P, series%style%segments - 1_I4P
            c0 = real(c, R8P) * h
            c1 = c0 + h
            if (min(max(v0, v1), c1) - max(min(v0, v1), c0) >= 0.5_R8P * h) then
               call backend%data_polygon([a, b, b, a], [c0 + inset, c0 + inset, c1 - inset, c1 - inset], &
                                         series%style%fill_color(), series%style%density, series%style%stroke_color(), &
                                         series%style%linewidth)
            else
               call backend%data_polygon([a, b, b, a], [c0 + inset, c0 + inset, c1 - inset, c1 - inset], &
                                         series%style%color, 1.0_R8P, 'none', 0.0_R8P, ghost=.true.)
            endif
         enddo
      endassociate
      endsubroutine draw_cells

      subroutine draw_fill
      !< One polygon per run of placeable points: the curve and back along its baseline (a line, the lower curve of a
      !< band, the bottom or top of the plot), or the curve closed on itself, or closed on a point; `above` and `below`
      !< keep the parts where the curve is above or below the baseline, the crossings inserted.
      logical, allocatable   :: ok(:)  !< Points placeable with their lower end.
      real(R8P), allocatable :: w(:)   !< Unit ordinates of the baseline.
      real(R8P), allocatable :: pu(:)  !< Run abscissae, crossings inserted [unit].
      real(R8P), allocatable :: pv(:)  !< Run ordinates [unit].
      real(R8P), allocatable :: pw(:)  !< Run baseline [unit].
      real(R8P)              :: p(2)   !< Point of `xy=` [unit].
      real(R8P)              :: t      !< Crossing parameter.
      integer(I4P)           :: a      !< First point of a run.
      integer(I4P)           :: b      !< Last point of a run.
      integer(I4P)           :: k      !< Point counter.
      integer(I4P)           :: m      !< Polygon points written.
      logical                :: based  !< Filled to a baseline.
      character(len=:), allocatable :: fill !< Fill color of a run (its first point's with `lc variable`).
      type(style_object)     :: row    !< Style of a run.

      associate(series => self%series(s))
         ok = valid
         allocate(w(n))
         w = 0.0_R8P
         based = allocated(series%ylow) .or. series%curve_to == 1_I4P .or. series%curve_to == 2_I4P
         ! to a vertical line: the left (y1) or right (y2) border, or x = V
         if (series%curve_to >= 4_I4P) then
            select case (series%curve_to)
            case (4_I4P)
               p(1) = 0.0_R8P
            case (5_I4P)
               p(1) = 1.0_R8P
            case default
               if (.not. xaxis%accepts(series%curve_point(1))) return
               p(1) = xaxis%to_unit(series%curve_point(1))
            endselect
         endif
         if (allocated(series%ylow)) then
            ok = ok .and. yaxis%accepts(series%ylow)
            where (ok) w = yaxis%to_unit(series%ylow)
         elseif (series%curve_to == 2_I4P) then
            w = 1.0_R8P
         endif
         if (series%curve_to == 3_I4P) then
            if (.not. (xaxis%accepts(series%curve_point(1)) .and. yaxis%accepts(series%curve_point(2)))) return
            p = [xaxis%to_unit(series%curve_point(1)), yaxis%to_unit(series%curve_point(2))]
         endif
         a = 1_I4P
         do while (a <= n)
            if (.not. ok(a)) then
               a = a + 1_I4P
               cycle
            endif
            b = a
            do while (b < n)
               if (.not. ok(b + 1_I4P)) exit
               b = b + 1_I4P
            enddo
            if (b > a) then
               fill = series%style%fill_color()
               if (allocated(series%colors)) then
                  if (size(series%colors) >= a) then
                     row = series%style
                     row%color = trim(series%colors(a))
                     fill = row%fill_color()
                  endif
               endif
               if (based) then
                  ! the run with the crossings of its baseline, then each side kept or flattened onto the baseline
                  if (allocated(pu)) deallocate(pu, pv, pw)
                  allocate(pu(2_I4P * (b - a) + 1_I4P), pv(2_I4P * (b - a) + 1_I4P), pw(2_I4P * (b - a) + 1_I4P))
                  m = 1_I4P
                  pu(1) = u(a)
                  pv(1) = v(a)
                  pw(1) = w(a)
                  do k = a, b - 1_I4P
                     if (series%curve_side /= 0_I4P .and. (v(k) - w(k)) * (v(k + 1_I4P) - w(k + 1_I4P)) < 0.0_R8P) then
                        t = (v(k) - w(k)) / ((v(k) - w(k)) - (v(k + 1_I4P) - w(k + 1_I4P)))
                        m = m + 1_I4P
                        pu(m) = u(k) + t * (u(k + 1_I4P) - u(k))
                        pw(m) = w(k) + t * (w(k + 1_I4P) - w(k))
                        pv(m) = pw(m)
                     endif
                     m = m + 1_I4P
                     pu(m) = u(k + 1_I4P)
                     pv(m) = v(k + 1_I4P)
                     pw(m) = w(k + 1_I4P)
                  enddo
                  if (series%curve_side > 0_I4P) pv(1:m) = max(pv(1:m), pw(1:m))
                  if (series%curve_side < 0_I4P) pv(1:m) = min(pv(1:m), pw(1:m))
                  call backend%data_polygon([pu(1:m), pu(m:1:-1)], [pv(1:m), pw(m:1:-1)], &
                                            fill, series%style%density, 'none', 0.0_R8P)
               elseif (series%curve_to == 3_I4P) then
                  call backend%data_polygon([u(a:b), p(1)], [v(a:b), p(2)], fill, &
                                            series%style%density, 'none', 0.0_R8P)
               elseif (series%curve_to >= 4_I4P) then
                  call backend%data_polygon([u(a:b), p(1), p(1)], [v(a:b), v(b), v(a)], fill, &
                                            series%style%density, 'none', 0.0_R8P)
               else
                  call backend%data_polygon(u(a:b), v(a:b), fill, series%style%density, 'none', &
                                            0.0_R8P)
                  if (series%fill_edges > 0_I4P .and. series%fill_border) then
                     ! a script's closed curve with a fill border: the curve drawn along (not its closing side), as
                     ! gnuplot 6.0
                     row = series%style
                     row%border = .true.
                     call backend%data_polyline(u(a:b), v(a:b), row%stroke_color(), row%linewidth, '')
                  endif
               endif
            endif
            a = b + 1_I4P
         enddo
      endassociate
      endsubroutine draw_fill

      subroutine draw_radial_bars
      !< The radial error bars of a polar panel (`radial_bars`: the ends x:y in xlow:ylow, xhigh:yhigh), each a line
      !< with its caps across it at both ends, as gnuplot's polar error bars.
      real(R8P)                     :: w     !< Plot width [px].
      real(R8P)                     :: h     !< Plot height [px].
      real(R8P)                     :: a(2)  !< Bar start [unit].
      real(R8P)                     :: b(2)  !< Bar end [unit].
      real(R8P)                     :: d(2)  !< Bar direction [px].
      real(R8P)                     :: c(2)  !< Half cap [px].
      real(R8P)                     :: width !< Bar width [px].
      character(len=:), allocatable :: color !< Bar color.
      integer(I4P)                  :: i     !< Point counter.
      integer(I4P)                  :: e     !< End counter.

      w = area(2) - area(1)
      h = area(4) - area(3)
      associate(series => self%series(s))
         width = series%style%linewidth
         if (self%errorbar_lw > 0.0_R8P) width = self%errorbar_lw
         do i = 1_I4P, n
            if (.not. valid(i)) cycle
            if (.not. (ieee_is_finite(series%xlow(i)) .and. ieee_is_finite(series%ylow(i)) .and. &
                       ieee_is_finite(series%xhigh(i)) .and. ieee_is_finite(series%yhigh(i)))) cycle
            if (.not. (xaxis%accepts(series%xlow(i)) .and. xaxis%accepts(series%xhigh(i)) .and. &
                       yaxis%accepts(series%ylow(i)) .and. yaxis%accepts(series%yhigh(i)))) cycle
            color = series%style%color
            if (allocated(series%colors)) then
               if (i <= size(series%colors, kind=I4P)) color = trim(series%colors(i))
            endif
            if (allocated(self%errorbar_color)) color = self%errorbar_color
            if (color == 'none') cycle
            a = [xaxis%to_unit(series%xlow(i)), yaxis%to_unit(series%ylow(i))]
            b = [xaxis%to_unit(series%xhigh(i)), yaxis%to_unit(series%yhigh(i))]
            call backend%data_polyline([a(1), b(1)], [a(2), b(2)], color, width, '')
            ! the caps across the bar, in pixels
            d = [(b(1) - a(1)) * w, (b(2) - a(2)) * h]
            if (norm2(d) <= 0.0_R8P) cycle
            c = 0.5_R8P * self%errorbar_size * CAP_LENGTH * [-d(2), d(1)] / norm2(d)
            do e = 1_I4P, 2_I4P
               associate(p => merge(a, b, e == 1_I4P))
                  call backend%data_polyline([p(1) - c(1) / w, p(1) + c(1) / w], [p(2) - c(2) / h, p(2) + c(2) / h], &
                                             color, width, '')
               endassociate
            enddo
         enddo
      endassociate
      endsubroutine draw_radial_bars

      subroutine draw_bars(low, high, axis, vertical)
      !< Error bars of the placeable points whose both ends are placeable on `axis`.
      real(R8P),         intent(in) :: low(:)   !< Bar starts.
      real(R8P),         intent(in) :: high(:)  !< Bar ends.
      type(axis_object), intent(in) :: axis     !< Axis of the bars.
      logical,           intent(in) :: vertical !< Vertical bars.
      logical, allocatable          :: ok(:)    !< Drawn bars.
      real(R8P), allocatable        :: a(:)     !< Unit bar starts.
      real(R8P), allocatable        :: b(:)     !< Unit bar ends.
      character(len=:), allocatable :: color    !< Bar color.
      real(R8P)                     :: width    !< Bar width [px].

      ok = valid .and. axis%accepts(low) .and. axis%accepts(high)
      if (.not. any(ok)) return
      a = axis%to_unit(pack(low, ok))
      b = axis%to_unit(pack(high, ok))
      associate(series => self%series(s))
         ! `set errorbars`: the cap length, the line
         color = series%style%color
         if (allocated(self%errorbar_color)) color = self%errorbar_color
         width = series%style%linewidth
         if (self%errorbar_lw > 0.0_R8P) width = self%errorbar_lw
         if (allocated(series%colors) .and. .not. allocated(self%errorbar_color)) then
            ! lc variable, lc palette z: each bar in its point's color
            block
               integer(I4P) :: i !< Point counter.
               integer(I4P) :: k !< Bar counter.

               k = 0_I4P
               do i = 1_I4P, size(ok, kind=I4P)
                  if (.not. ok(i)) cycle
                  k = k + 1_I4P
                  if (i > size(series%colors, kind=I4P)) cycle
                  if (series%colors(i) == 'none') cycle
                  if (vertical) then
                     call backend%data_bars([u(i)], a(k:k), [u(i)], b(k:k), trim(series%colors(i)), width, &
                                            self%errorbar_size * CAP_LENGTH, .true.)
                  else
                     call backend%data_bars(a(k:k), [v(i)], b(k:k), [v(i)], trim(series%colors(i)), width, &
                                            self%errorbar_size * CAP_LENGTH, .false.)
                  endif
               enddo
            endblock
         elseif (vertical) then
            call backend%data_bars(pack(u, ok), a, pack(u, ok), b, color, width, self%errorbar_size * CAP_LENGTH, .true.)
         else
            call backend%data_bars(a, pack(v, ok), b, pack(v, ok), color, width, self%errorbar_size * CAP_LENGTH, .false.)
         endif
      endassociate
      endsubroutine draw_bars
   endsubroutine draw_series


   subroutine draw_pie(self, backend, box, font_size)
   !< A pie panel in the box (left, right, top, bottom) [px]: the slices of the values, from 12 o'clock clockwise in the
   !< linetype colors, a hole of the donut fraction of the radius; the key at the right, an entry per slice with its
   !< label and percentage.
   class(axes_state),    intent(in)    :: self      !< Panel.
   class(backend_object), intent(inout) :: backend   !< Output device.
   real(R8P),             intent(in)    :: box(4)    !< Box: left, right, top, bottom [px].
   real(R8P),             intent(in)    :: font_size !< Font size [px].
   character(len=:), allocatable        :: labels(:) !< Key entries.
   real(R8P), allocatable               :: px(:)     !< Slice outline [px from the centre].
   real(R8P), allocatable               :: py(:)     !< Slice outline [px from the centre, upward].
   real(R8P)                            :: total     !< Sum of the values.
   real(R8P)                            :: start     !< Slice start angle [deg].
   real(R8P)                            :: span      !< Slice angle [deg].
   real(R8P)                            :: key_width !< Key width [px].
   real(R8P)                            :: centre(2) !< Pie centre [px].
   real(R8P)                            :: r         !< Pie radius [px].
   real(R8P)                            :: yk        !< Key row centre [px].
   integer(I4P)                         :: k         !< Slice counter.
   integer(I4P)                         :: m         !< Slices.

   associate(series => self%series(1))
      m = size(series%values, kind=I4P)
      total = sum(series%values, mask=ieee_is_finite(series%values))
      allocate(character(len=64) :: labels(m))
      key_width = 0.0_R8P
      do k = 1_I4P, m
         labels(k) = ''
         if (allocated(series%xlabels)) labels(k) = trim(series%xlabels(k))
         if (total > 0.0_R8P .and. ieee_is_finite(series%values(k))) &
            labels(k) = trim(labels(k))//' '//int_str(int(nint(100.0_R8P * series%values(k) / total), I8P))//'%'
         labels(k) = adjustl(labels(k))
         key_width = max(key_width, backend%text_width(trim(labels(k)), '', font_size))
      enddo
      key_width = key_width + font_size + GAP + SAMPLE_LENGTH * font_size + GAP
      if (.not. self%key) key_width = 0.0_R8P
      r = 0.45_R8P * min(box(2) - box(1) - key_width, box(4) - box(3))
      centre = [0.5_R8P * (box(1) + box(2) - key_width), 0.5_R8P * (box(3) + box(4))]
      call backend%begin_group('fs-pie')
      if (total > 0.0_R8P .and. r > 0.0_R8P) then
         start = 90.0_R8P
         do k = 1_I4P, m
            if (.not. ieee_is_finite(series%values(k))) cycle
            span = 360.0_R8P * series%values(k) / total
            if (span <= 0.0_R8P) cycle
            call outline(r, series%donut * r, start - span, start, px, py)
            call backend%polygon(centre(1) + px, centre(2) - py, slice_color(k), series%style%density, &
                                 merge('white', 'none ', series%style%border), 1.0_R8P)
            start = start - span
         enddo
      endif
      if (self%key) then
         do k = 1_I4P, m
            yk = box(3) + GAP + (real(k, R8P) - 0.5_R8P) * LINE_HEIGHT * font_size
            call backend%polygon([box(2) - SAMPLE_LENGTH * font_size, box(2), box(2), box(2) - SAMPLE_LENGTH * font_size], &
                                 [yk + 0.35_R8P * font_size, yk + 0.35_R8P * font_size, yk - 0.35_R8P * font_size, &
                                  yk - 0.35_R8P * font_size], slice_color(k), series%style%density, 'none', 0.0_R8P)
            call backend%text(box(2) - SAMPLE_LENGTH * font_size - GAP, yk + 0.35_R8P * font_size, trim(labels(k)), 'end')
         enddo
      endif
      call backend%end_group
   endassociate
   contains
      pure function slice_color(k) result(color)
      !< Color of the `k`-th slice: the linetype color `k`.
      integer(I4P), intent(in)      :: k     !< Slice.
      character(len=:), allocatable :: color !< SVG color.

      color = default_color(k, self%linecolors)
      endfunction slice_color
   endsubroutine draw_pie


   subroutine draw_gauges(self, backend, box, font_size)
   !< Gauges side by side in the box (left, right, top, bottom) [px], one per series: a track of 270 degrees from 7:30
   !< clockwise to 4:30, faint, lit from its start to the last finite value over the gauge scale (in `segments` cells
   !< if set, a cell lit when covered at least half); the scale ticks outside, the value in seven-segment digits under
   !< the centre, titled by the series.
   class(axes_state),    intent(in)    :: self      !< Panel.
   class(backend_object), intent(inout) :: backend   !< Output device.
   real(R8P),             intent(in)    :: box(4)    !< Box: left, right, top, bottom [px].
   real(R8P),             intent(in)    :: font_size !< Font size [px].
   real(R8P), parameter                 :: START = 225.0_R8P !< Sweep start [deg, counterclockwise from 3 o'clock].
   real(R8P), parameter                 :: SWEEP = 270.0_R8P !< Sweep [deg], clockwise.
   real(R8P), parameter                 :: DEG = 4.0_R8P * atan(1.0_R8P) / 180.0_R8P !< Degrees to radians.
   type(tick_object), allocatable       :: ticks(:)  !< Scale ticks.
   integer(I4P), allocatable            :: masks(:)  !< Digit cells.
   character(len=:), allocatable        :: prefix    !< Text before the digits.
   character(len=:), allocatable        :: suffix    !< Text after the digits.
   real(R8P), allocatable               :: px(:)     !< Outline [px from the centre].
   real(R8P), allocatable               :: py(:)     !< Outline [px from the centre, upward].
   real(R8P)                            :: cell      !< Width of a gauge [px].
   real(R8P)                            :: r         !< Track outer radius [px].
   real(R8P)                            :: c(2)      !< Gauge centre [px].
   real(R8P)                            :: t         !< Lit fraction of the sweep.
   real(R8P)                            :: value     !< Reading.
   real(R8P)                            :: a         !< Angle [deg].
   real(R8P)                            :: lo        !< Scale start.
   real(R8P)                            :: hi        !< Scale end.
   real(R8P)                            :: ext(2)    !< Digits size [px].
   real(R8P)                            :: hd        !< Digit height [px].
   real(R8P)                            :: gap       !< Gap between cells [deg].
   integer(I4P)                         :: g         !< Gauge counter.
   integer(I4P)                         :: k         !< Counter.

   cell = (box(2) - box(1)) / real(size(self%series), R8P)
   r = min(0.36_R8P * cell, (box(4) - box(3)) / 2.6_R8P)
   call backend%begin_group('fs-gauges')
   do g = 1_I4P, size(self%series, kind=I4P)
      associate(series => self%series(g))
         c = [box(1) + (real(g, R8P) - 0.5_R8P) * cell, box(3) + 1.35_R8P * r]
         lo = series%scale(1)
         hi = series%scale(2)
         value = last_finite(series%y)
         t = 0.0_R8P
         if (ieee_is_finite(value)) t = min(1.0_R8P, max(0.0_R8P, (value - lo) / (hi - lo)))
         if (series%style%segments > 0_I4P) then
            gap = 0.08_R8P * SWEEP / real(series%style%segments, R8P)
            do k = 0_I4P, series%style%segments - 1_I4P
               call outline(r, 0.78_R8P * r, START - SWEEP * real(k + 1_I4P, R8P) / real(series%style%segments, R8P) + gap, &
                            START - SWEEP * real(k, R8P) / real(series%style%segments, R8P) - gap, px, py)
               if (t * real(series%style%segments, R8P) >= real(k, R8P) + 0.5_R8P) then
                  call backend%polygon(c(1) + px, c(2) - py, series%style%fill_color(), series%style%density, 'none', &
                                       0.0_R8P)
               else
                  call backend%polygon(c(1) + px, c(2) - py, series%style%color, 1.0_R8P, 'none', 0.0_R8P, ghost=.true.)
               endif
            enddo
         else
            call outline(r, 0.78_R8P * r, START - SWEEP, START, px, py)
            call backend%polygon(c(1) + px, c(2) - py, series%style%color, 1.0_R8P, 'none', 0.0_R8P, ghost=.true.)
            if (t > 0.0_R8P) then
               call outline(r, 0.78_R8P * r, START - SWEEP * t, START, px, py)
               call backend%polygon(c(1) + px, c(2) - py, series%style%fill_color(), series%style%density, 'none', 0.0_R8P)
            endif
         endif
         ! the scale: ticks outside the track, never extended beyond its ends
         a = min(lo, hi)
         t = max(lo, hi)
         call linear_ticks(a, t, SWEEP * DEG * r, .false., .false., ticks)
         do k = 1_I4P, size(ticks, kind=I4P)
            a = (START - SWEEP * (ticks(k)%value - lo) / (hi - lo)) * DEG
            call backend%polyline([c(1) + 1.03_R8P * r * cos(a), c(1) + 1.12_R8P * r * cos(a)], &
                                  [c(2) - 1.03_R8P * r * sin(a), c(2) - 1.12_R8P * r * sin(a)], FRAME_COLOR, 1.0_R8P, '')
            call backend%text(c(1) + 1.3_R8P * r * cos(a), c(2) - 1.3_R8P * r * sin(a) + 0.35_R8P * font_size, &
                              ticks(k)%label, 'middle', sup=ticks(k)%sup)
         enddo
         ! the reading in digits under the centre, titled by the series
         call readout_glass(series%format, value, masks, prefix, suffix)
         hd = max(font_size, 0.24_R8P * r)
         ext = backend%readout_extent(hd, size(masks, kind=I4P), series%title, prefix, suffix, font_size)
         call backend%readout(c(1) - 0.5_R8P * ext(1), c(2) - 0.15_R8P * r, hd, masks, series%title, prefix, suffix, &
                              series%style%color, font_size)
      endassociate
   enddo
   call backend%end_group
   endsubroutine draw_gauges


   subroutine draw_radar(self, backend, box, font_size)
   !< A radar (spider) chart in the box (left, right, top, bottom) [px]: a spoke per row, from 12 o'clock clockwise,
   !< named by the `xtic` labels of the first series having them; rings at the ticks of the common radial scale (from 0,
   !< or the smallest value if negative, extended to a tick); a polygon per series; the key at the right.
   class(axes_state),    intent(in)    :: self      !< Panel.
   class(backend_object), intent(inout) :: backend   !< Output device.
   real(R8P),             intent(in)    :: box(4)    !< Box: left, right, top, bottom [px].
   real(R8P),             intent(in)    :: font_size !< Font size [px].
   real(R8P), parameter                 :: DEG = 4.0_R8P * atan(1.0_R8P) / 180.0_R8P !< Degrees to radians.
   type(tick_object), allocatable       :: ticks(:)  !< Radial ticks.
   character(len=:), allocatable        :: names(:)  !< Spoke names.
   character(len=:), allocatable        :: labels(:) !< Key entries.
   character(len=:), allocatable        :: colors(:) !< Key colors.
   real(R8P), allocatable               :: rx(:)     !< Polygon abscissae [px].
   real(R8P), allocatable               :: ry(:)     !< Polygon ordinates [px].
   real(R8P)                            :: lo        !< Radial scale start.
   real(R8P)                            :: hi        !< Radial scale end.
   real(R8P)                            :: key_width !< Key width [px].
   real(R8P)                            :: radius    !< Chart radius [px].
   real(R8P)                            :: c(2)      !< Centre [px].
   real(R8P)                            :: a         !< Spoke angle [rad].
   real(R8P)                            :: f         !< Radial fraction.
   integer(I4P)                         :: m         !< Spokes.
   integer(I4P)                         :: s         !< Series counter.
   integer(I4P)                         :: k         !< Counter.

   m = 0_I4P
   lo = 0.0_R8P
   hi = -huge(1.0_R8P)
   allocate(character(len=1) :: names(0))
   do s = 1_I4P, size(self%series, kind=I4P)
      associate(series => self%series(s))
         m = max(m, size(series%y, kind=I4P))
         if (any(ieee_is_finite(series%y))) then
            lo = min(lo, minval(series%y, mask=ieee_is_finite(series%y)))
            hi = max(hi, maxval(series%y, mask=ieee_is_finite(series%y)))
         endif
         if (size(names) == 0 .and. allocated(series%xlabels)) names = series%xlabels
      endassociate
   enddo
   if (hi <= lo) hi = lo + 1.0_R8P
   radius = 0.4_R8P * min(box(2) - box(1), box(4) - box(3))
   call linear_ticks(lo, hi, radius, .false., .true., ticks)
   allocate(character(len=64) :: labels(size(self%series)), colors(size(self%series)))
   do s = 1_I4P, size(self%series, kind=I4P)
      labels(s) = self%series(s)%title
      colors(s) = self%series(s)%style%color
   enddo
   key_width = 0.0_R8P
   if (self%key) key_width = chart_key_width(backend, labels, font_size)
   radius = 0.4_R8P * min(box(2) - box(1) - key_width, box(4) - box(3) - 2.0_R8P * LINE_HEIGHT * font_size)
   c = [0.5_R8P * (box(1) + box(2) - key_width), 0.5_R8P * (box(3) + box(4))]
   call backend%begin_group('fs-radar')
   allocate(rx(m), ry(m))
   ! the web: a ring per tick, a spoke per row with its name
   do k = 1_I4P, size(ticks, kind=I4P)
      f = (ticks(k)%value - lo) / (hi - lo)
      if (f <= 0.0_R8P) cycle
      call spokes(f * radius)
      call backend%polygon(rx, ry, 'none', 1.0_R8P, GRID_COLOR, 0.5_R8P)
      call backend%text(c(1) + 0.3_R8P * font_size, c(2) - f * radius - 0.2_R8P * font_size, ticks(k)%label, 'start', &
                        sup=ticks(k)%sup)
   enddo
   do k = 1_I4P, m
      a = (90.0_R8P - 360.0_R8P * real(k - 1_I4P, R8P) / real(m, R8P)) * DEG
      call backend%polyline([c(1), c(1) + radius * cos(a)], [c(2), c(2) - radius * sin(a)], GRID_COLOR, 0.5_R8P, '')
      if (k <= size(names)) call backend%text(c(1) + 1.18_R8P * radius * cos(a), &
                                              c(2) - 1.18_R8P * radius * sin(a) + 0.35_R8P * font_size, trim(names(k)), &
                                              merge('start ', merge('end   ', 'middle', cos(a) < -0.2_R8P), &
                                                    cos(a) > 0.2_R8P))
   enddo
   ! a polygon per series, its undefined values at the centre
   do s = 1_I4P, size(self%series, kind=I4P)
      associate(series => self%series(s))
         do k = 1_I4P, m
            a = (90.0_R8P - 360.0_R8P * real(k - 1_I4P, R8P) / real(m, R8P)) * DEG
            f = 0.0_R8P
            if (k <= size(series%y)) then
               if (ieee_is_finite(series%y(k))) f = (series%y(k) - lo) / (hi - lo)
            endif
            rx(k) = c(1) + f * radius * cos(a)
            ry(k) = c(2) - f * radius * sin(a)
         enddo
         call backend%polygon(rx, ry, series%style%fill_color(), series%style%density, series%style%color, &
                              max(1.0_R8P, series%style%linewidth))
      endassociate
   enddo
   if (self%key) call chart_key(backend, box(2), box(3), labels, colors, 1.0_R8P, font_size)
   call backend%end_group
   contains
      subroutine spokes(rr)
      !< The ring of radius `rr` through the spokes, into `rx`, `ry`.
      real(R8P), intent(in) :: rr !< Ring radius [px].
      integer(I4P)          :: j  !< Spoke counter.

      do j = 1_I4P, m
         a = (90.0_R8P - 360.0_R8P * real(j - 1_I4P, R8P) / real(m, R8P)) * DEG
         rx(j) = c(1) + rr * cos(a)
         ry(j) = c(2) - rr * sin(a)
      enddo
      endsubroutine spokes
   endsubroutine draw_radar


   subroutine draw_rose(self, backend, box, font_size)
   !< A rose (Nightingale) chart in the box (left, right, top, bottom) [px]: equal sectors from 12 o'clock clockwise, one
   !< per row in the linetype colors, the sector area proportional to the value (its radius with `linear`); rings at the
   !< ticks of the value scale; the key at the right, the sector names.
   class(axes_state),    intent(in)    :: self      !< Panel.
   class(backend_object), intent(inout) :: backend   !< Output device.
   real(R8P),             intent(in)    :: box(4)    !< Box: left, right, top, bottom [px].
   real(R8P),             intent(in)    :: font_size !< Font size [px].
   type(tick_object), allocatable       :: ticks(:)  !< Value ticks.
   character(len=:), allocatable        :: labels(:) !< Key entries.
   character(len=:), allocatable        :: colors(:) !< Key colors.
   real(R8P), allocatable               :: px(:)     !< Outline [px from the centre].
   real(R8P), allocatable               :: py(:)     !< Outline [px from the centre, upward].
   real(R8P)                            :: lo        !< Scale start (0).
   real(R8P)                            :: hi        !< Scale end.
   real(R8P)                            :: key_width !< Key width [px].
   real(R8P)                            :: radius    !< Chart radius [px].
   real(R8P)                            :: c(2)      !< Centre [px].
   real(R8P)                            :: span      !< Sector angle [deg].
   integer(I4P)                         :: m         !< Sectors.
   integer(I4P)                         :: k         !< Counter.

   associate(series => self%series(1))
      m = size(series%values, kind=I4P)
      lo = 0.0_R8P
      hi = 1.0_R8P
      if (any(ieee_is_finite(series%values))) hi = max(hi * tiny(1.0_R8P), maxval(series%values, &
                                                                                  mask=ieee_is_finite(series%values)))
      call linear_ticks(lo, hi, 100.0_R8P, .false., .true., ticks)
      allocate(character(len=64) :: labels(m), colors(m))
      do k = 1_I4P, m
         labels(k) = ''
         if (allocated(series%xlabels)) labels(k) = trim(series%xlabels(k))
         colors(k) = default_color(k, self%linecolors)
      enddo
      key_width = 0.0_R8P
      if (self%key .and. allocated(series%xlabels)) key_width = chart_key_width(backend, labels, font_size)
      radius = 0.45_R8P * min(box(2) - box(1) - key_width, box(4) - box(3))
      c = [0.5_R8P * (box(1) + box(2) - key_width), 0.5_R8P * (box(3) + box(4))]
      call backend%begin_group('fs-rose')
      span = 360.0_R8P / real(max(1_I4P, m), R8P)
      do k = 1_I4P, m
         if (.not. ieee_is_finite(series%values(k))) cycle
         if (series%values(k) <= 0.0_R8P) cycle
         call outline(radius * fraction(series%values(k)), 0.0_R8P, 90.0_R8P - span * real(k, R8P), &
                      90.0_R8P - span * real(k - 1_I4P, R8P), px, py)
         call backend%polygon(c(1) + px, c(2) - py, default_color(k, self%linecolors), series%style%density, &
                              merge('white', 'none ', series%style%border), 1.0_R8P)
      enddo
      ! the scale over the sectors: rings and their values on the 12 o'clock line
      do k = 1_I4P, size(ticks, kind=I4P)
         if (ticks(k)%value <= 0.0_R8P) cycle
         call outline(radius * fraction(ticks(k)%value), 0.0_R8P, 0.0_R8P, 360.0_R8P, px, py)
         call backend%polygon(c(1) + px, c(2) - py, 'none', 1.0_R8P, GRID_COLOR, 0.5_R8P)
         call backend%text(c(1) + 0.3_R8P * font_size, c(2) - radius * fraction(ticks(k)%value) - 0.2_R8P * font_size, &
                           ticks(k)%label, 'start', sup=ticks(k)%sup)
      enddo
      if (self%key .and. allocated(series%xlabels)) call chart_key(backend, box(2), box(3), labels, colors, &
                                                                   series%style%density, font_size)
      call backend%end_group
   endassociate
   contains
      pure function fraction(v) result(f)
      !< Radius fraction of the value `v`: its square root over the scale (the area by value), or linear.
      real(R8P), intent(in) :: v !< Value.
      real(R8P)             :: f !< Fraction of the radius.

      if (self%series(1)%linear) then
         f = v / hi
      else
         f = sqrt(max(0.0_R8P, v) / hi)
      endif
      endfunction fraction
   endsubroutine draw_rose


   subroutine draw_polar_grid(self, backend)
   !< Draw the polar grid in the plot area: rings at the major r ticks, spokes every `grid_polar` degrees of theta.
   class(axes_state),    intent(in)    :: self    !< Panel.
   class(backend_object), intent(inout) :: backend !< Output device.
   real(R8P)                            :: radius  !< Largest radius [r units from the pole].
   real(R8P)                            :: rho     !< Ring radius [r units from the pole].
   real(R8P)                            :: largest !< Largest ring drawn [r units from the pole].
   real(R8P)                            :: a       !< Page angle [rad].
   real(R8P)                            :: turn(CIRCLE_SIDES + 1) !< Angles of the circle vertices [rad].
   integer(I4P)                         :: t       !< Tick counter.
   integer(I4P)                         :: k       !< Vertex or spoke counter.
   character(len=:), allocatable        :: color   !< Line color.
   character(len=:), allocatable        :: dashes  !< Dash array.

   turn = [(2.0_R8P * PI_R8 * real(k, R8P) / real(CIRCLE_SIDES, R8P), k = 0_I4P, CIRCLE_SIDES)]
   radius = polar_rho(self%raxis, self%raxis%hi)
   ! the grid's line: its color, width and dash type (`set grid polar lt -1 lw .5`: black, solid), as the rectangular
   color = GRID_COLOR
   if (allocated(self%grid_lc)) color = self%grid_lc
   dashes = self%grid_dash_array()
   largest = 0.0_R8P
   do t = 1_I4P, size(self%raxis%ticks, kind=I4P)
      if (.not. self%raxis%ticks(t)%major) cycle
      rho = polar_rho(self%raxis, self%raxis%ticks(t)%value)
      if (rho <= 0.0_R8P .or. rho > radius * (1.0_R8P + 1.0e-9_R8P)) cycle
      call backend%data_polyline(self%xaxis%to_unit(rho * cos(turn)), self%yaxis%to_unit(rho * sin(turn)), color, &
                                 self%grid_lw, dashes)
      largest = max(largest, rho)
   enddo
   ! the spokes up to the largest ring drawn (gnuplot's largest_polar_circle), else to the largest r
   if (largest > 0.0_R8P) radius = largest
   k = 0_I4P
   ! a step of a full turn (`set grid r` alone): the rings only
   do while (real(k, R8P) * self%grid_polar < 360.0_R8P - 1.0e-9_R8P .and. self%grid_polar < 360.0_R8P .and. &
             self%grid_polar > 0.0_R8P)
      a = self%page_angle(real(k, R8P) * self%grid_polar)
      call backend%data_polyline(self%xaxis%to_unit([0.0_R8P, radius * cos(a)]), &
                                 self%yaxis%to_unit([0.0_R8P, radius * sin(a)]), color, self%grid_lw, dashes)
      k = k + 1_I4P
   enddo
   ! `set grid` without polar: the spokes at the theta ticks the user set (gnuplot's; none at the automatic ones)
   if (self%grid_polar > 0.0_R8P .or. self%ttics%mode == TICS_NONE) return
   if (self%ttics%mode /= TICS_FIXED .and. .not. allocated(self%ttics%list)) return
   block
      type(tick_object), allocatable :: thetas(:) !< Theta ticks.
      type(tics_object)              :: tics      !< Their settings.
      real(R8P)                      :: lo, hi    !< A turn [deg].

      tics = self%ttics
      lo = 0.0_R8P
      hi = 360.0_R8P
      if (allocated(tics%list)) tics%list%value = modulo(tics%list%value, 360.0_R8P)
      if (tics%mode == TICS_FIXED .and. tics%series) then
         call linear_ticks(lo, hi, 1.0_R8P, .false., .false., thetas, tics)
      else
         allocate(thetas(0))
      endif
      if (allocated(tics%list)) call merge_list(tics, lo, hi, thetas)
      do k = 1_I4P, size(thetas, kind=I4P)
         if (.not. thetas(k)%major) cycle
         if (thetas(k)%value >= 360.0_R8P - 1.0e-9_R8P .and. any(thetas%value <= 1.0e-9_R8P)) cycle
         a = self%page_angle(thetas(k)%value)
         call backend%data_polyline(self%xaxis%to_unit([0.0_R8P, radius * cos(a)]), &
                                    self%yaxis%to_unit([0.0_R8P, radius * sin(a)]), color, self%grid_lw, dashes)
      enddo
   endblock
   endsubroutine draw_polar_grid


   subroutine draw_polar_axes(self, backend, area, font_size)
   !< Draw the ticks of the radial axis (a line from the pole to the largest r towards the right of the page whatever
   !< the theta origin, drawn with the data) and their labels below it, as gnuplot; and the theta labels (`ttics`)
   !< outside the largest r, with ticks on the polar border (minor ones too, `set mttics`). Page geometry: hidden by
   !< the viewer while zoomed.
   class(axes_state),    intent(in)    :: self      !< Panel.
   class(backend_object), intent(inout) :: backend   !< Output device.
   real(R8P),             intent(in)    :: area(4)   !< Plot area: left, right, top, bottom [px].
   real(R8P),             intent(in)    :: font_size !< Font size [px].
   type(tick_object), allocatable       :: thetas(:) !< Theta labels.
   type(tics_object)                    :: tics      !< Theta label settings.
   character(len=:), allocatable        :: message   !< Settings problem.
   character(len=6)                     :: anchor    !< Label anchor.
   real(R8P)                            :: cx        !< Pole abscissa [px].
   real(R8P)                            :: cy        !< Pole ordinate [px].
   real(R8P)                            :: sx        !< Horizontal scale [px per r unit].
   real(R8P)                            :: sy        !< Vertical scale [px per r unit].
   real(R8P)                            :: radius    !< Largest radius [r units from the pole].
   real(R8P)                            :: p         !< Tick abscissa [px].
   real(R8P)                            :: a         !< Page angle [rad].
   real(R8P)                            :: lo        !< Theta range start [deg].
   real(R8P)                            :: hi        !< Theta range end [deg].
   real(R8P)                            :: length    !< Tick length [px].
   integer(I4P)                         :: t         !< Tick counter.
   logical                              :: only_list !< An added list alone.

   associate(left => area(1), right => area(2), top => area(3), bottom => area(4))
      cx = left + self%xaxis%to_unit(0.0_R8P) * (right - left)
      cy = bottom - self%yaxis%to_unit(0.0_R8P) * (bottom - top)
      sx = (right - left) / (self%xaxis%hi - self%xaxis%lo)
      sy = (bottom - top) / (self%yaxis%hi - self%yaxis%lo)
   endassociate
   radius = polar_rho(self%raxis, self%raxis%hi)
   if (self%raxis_on) then
      do t = 1_I4P, size(self%raxis%ticks, kind=I4P)
         p = cx + polar_rho(self%raxis, self%raxis%ticks(t)%value) * sx
         length = tick_length(self%raxis%tics, self%raxis%ticks(t)%major)
         call backend%polyline([p, p], [cy, cy - length], FRAME_COLOR, 1.0_R8P, '')
         if (.not. self%raxis%ticks(t)%major) cycle
         if (self%raxis%tics%rotate /= 0.0_R8P .and. backend%rotates_text()) then
            ! gnuplot `set rtics rotate by A`: right-justified at the tick, turned by A (counterclockwise)
            call backend%text(p + 0.325_R8P * font_size, cy + 0.45_R8P * font_size, self%raxis%ticks(t)%label, 'end', &
                              sup=self%raxis%ticks(t)%sup, rotate=-self%raxis%tics%rotate)
         else
            call backend%text(p, cy + GAP + font_size, self%raxis%ticks(t)%label, 'middle', sup=self%raxis%ticks(t)%sup)
         endif
      enddo
   endif
   ! gnuplot `set rlabel`: centred over the middle of the radial axis, two character heights (1.5 font sizes each)
   ! above its tick labels, shifted by its offset [characters, y up]
   if (self%raxis%has_label()) then
      backend%literal = self%label_plain(5)
      backend%boxed = btest(self%label_boxed, 4_I4P)
      backend%font = self%label_font(5)
      p = cx + 0.5_R8P * radius * sx + self%label_offset(1, 5) * CHAR_WIDTH * font_size
      if (len_trim(self%label_color(5)) > 0) then
         call backend%text(p, cy + GAP - 2.0_R8P * font_size - self%label_offset(2, 5) * CHAR_HEIGHT * font_size, &
                           self%raxis%label, &
                           'middle', color=trim(self%label_color(5)))
      else
         call backend%text(p, cy + GAP - 2.0_R8P * font_size - self%label_offset(2, 5) * CHAR_HEIGHT * font_size, &
                           self%raxis%label, &
                           'middle')
      endif
      backend%literal = .false.
      backend%boxed = .false.
      backend%font = font_object()
   endif
   if (self%ttics%mode == TICS_NONE) return
   tics = self%ttics
   ! the theta labels in their font (gnuplot `set ttics font`)
   backend%font = tics%font
   ! a list added to the automatic ticks (`set ttics add (...)`): its items alone, as gnuplot (which draws no
   ! automatic theta ticks); without one, automatic: every 45 degrees from 0
   only_list = .false.
   if (tics%mode /= TICS_FIXED .and. allocated(tics%list)) only_list = size(tics%list) > 0
   if (tics%mode /= TICS_FIXED) call tics%set_fixed('45', '0', '', message)
   lo = 0.0_R8P
   hi = 360.0_R8P
   ! the items at their angle within a turn (-90 is 270)
   if (allocated(tics%list)) tics%list%value = modulo(tics%list%value, 360.0_R8P)
   if (tics%series .and. .not. only_list) then
      call linear_ticks(lo, hi, 1.0_R8P, .false., .false., thetas, tics)
   else
      allocate(thetas(0))
   endif
   ! an explicit list (`set ttics add ("pi" 180)`), its items replacing the ticks at their angles
   if (allocated(tics%list)) call merge_list(tics, lo, hi, thetas)
   do t = 1_I4P, size(thetas, kind=I4P)
      ! a full turn names the start direction again
      if (thetas(t)%value >= 360.0_R8P - 1.0e-9_R8P .and. any(thetas%value <= 1.0e-9_R8P)) cycle
      a = self%page_angle(thetas(t)%value)
      ! the minor ticks (`set mttics`) only on the polar border, unlabelled, as gnuplot's
      length = merge(TICK_MAJOR, TICK_MINOR, thetas(t)%major)
      if (self%border_polar) call backend%polyline([cx + radius * sx * cos(a), cx + (radius * sx - length) * cos(a)], &
                                                   [cy - radius * sy * sin(a), cy - (radius * sy - length) * sin(a)], &
                                                   FRAME_COLOR, 1.0_R8P, '')
      if (.not. thetas(t)%major) cycle
      if (tics%rotate /= 0.0_R8P .and. backend%rotates_text()) then
         ! gnuplot `set ttics rotate`: centred at 1.1 radii (plus 0.05 per `offset`), turned along the angle
         block
            real(R8P) :: r  !< Label distance [px].
            real(R8P) :: q  !< Rotation [rad, clockwise].

            r = radius * sx * (1.1_R8P + 0.05_R8P * tics%offset(1))
            q = (90.0_R8P - a * 180.0_R8P / PI_R8) * PI_R8 / 180.0_R8P
            call backend%text(cx + r * cos(a) - 0.35_R8P * font_size * sin(q), &
                              cy - r * sin(a) + 0.35_R8P * font_size * cos(q), thetas(t)%label, 'middle', &
                              sup=thetas(t)%sup, rotate=90.0_R8P - a * 180.0_R8P / PI_R8)
         endblock
         cycle
      endif
      anchor = 'middle'
      if (cos(a) > 0.3_R8P) anchor = 'start'
      if (cos(a) < -0.3_R8P) anchor = 'end'
      ! `offset R`: out by 0.05 radii per unit, gnuplot's radial use of it
      call backend%text(cx + (radius * sx * (1.0_R8P + 0.05_R8P * tics%offset(1)) + GAP) * cos(a), &
                        cy - (radius * sy * (1.0_R8P + 0.05_R8P * tics%offset(1)) + GAP + 0.5_R8P * font_size) * &
                        sin(a) + 0.35_R8P * font_size, thetas(t)%label, trim(anchor), sup=thetas(t)%sup)
   enddo
   backend%font = font_object()
   endsubroutine draw_polar_axes


   function parallel_axis(self, k, npx, members) result(axis)
   !< The parallel axis `k` (`set paxis k`, else autoscaled without extension and without ticks) set up for the values
   !< of the `k`-th series (of the series `members`, the spoke of each spider plot group), `npx` pixels long.
   class(axes_state), intent(in)           :: self       !< Panel.
   integer(I4P),       intent(in)           :: k          !< Axis number.
   real(R8P),          intent(in)           :: npx        !< Axis length [px].
   integer(I4P),       intent(in), optional :: members(:) !< Series of the axis, the `k`-th alone if absent.
   type(axis_object)                        :: axis       !< Axis.
   real(R8P), allocatable                   :: v(:)       !< Finite values.
   integer(I4P)                             :: m          !< Member counter.

   axis = paxis_default()
   if (allocated(self%paxes)) then
      if (k <= size(self%paxes)) axis = self%paxes(k)%axis
   endif
   if (present(members)) then
      allocate(v(0))
      do m = 1_I4P, size(members, kind=I4P)
         associate(series => self%series(members(m)))
            v = [v, pack(series%y, ieee_is_finite(series%y))]
         endassociate
      enddo
   else
      associate(series => self%series(k))
         v = pack(series%y, ieee_is_finite(series%y))
      endassociate
   endif
   if (size(v) > 0) then
      call axis%setup(minval(v), maxval(v), .true., npx)
   else
      call axis%setup(0.0_R8P, 1.0_R8P, .false., npx)
   endif
   endfunction parallel_axis


   subroutine render_parallel(self, backend, x0, y0, width, height, font_size)
   !< A parallel axis plot laid out as gnuplot 6.0 lays it out on a vector device (probed on parallel.dem): a 2D plot,
   !< boundary.c's margins (2.5 h_char at the left without y tics, 3 at the right, `set bmargin` honoured), the title
   !< centred on the plot, the border as set; its x axis over the axes' positions one unit beyond them (or `set
   !< xrange`), its tick labels the explicit titles at the axes (else the x tics as set: `format "axis %g"`); the lines
   !< and the axes, each with its own scale and ticks, over the plot area.
   class(axes_state),    intent(inout) :: self      !< Panel.
   class(backend_object), intent(inout) :: backend   !< Output device.
   real(R8P),             intent(in)    :: x0        !< Panel box left [px].
   real(R8P),             intent(in)    :: y0        !< Panel box top [px].
   real(R8P),             intent(in)    :: width     !< Panel box width [px].
   real(R8P),             intent(in)    :: height    !< Panel box height [px].
   real(R8P),             intent(in)    :: font_size !< Font size [px].
   real(R8P), allocatable               :: pos(:)    !< Axis positions on x.
   real(R8P)                            :: area(4)   !< Plot area: left, right, top, bottom [px].
   real(R8P)                            :: xr(2)     !< x range.
   integer(I4P)                         :: n         !< Axes.
   integer(I4P)                         :: k, t      !< Axis, tick counters.
   logical                              :: titled    !< Some axis is named by an explicit title.

   n = size(self%series, kind=I4P)
   allocate(pos(n))
   titled = .false.
   do k = 1_I4P, n
      pos(k) = real(k, R8P)
      if (self%series(k)%at_set) pos(k) = self%series(k)%at
      if (len(self%series(k)%title) > 0 .and. .not. self%series(k)%title_auto) titled = .true.
   enddo
   xr = [minval(pos) - 1.0_R8P, maxval(pos) + 1.0_R8P]
   if (self%xaxis%min_fixed) xr(1) = self%xaxis%min_user
   if (self%xaxis%max_fixed) xr(2) = self%xaxis%max_user
   self%xaxis%tight = .true.
   call self%xaxis%setup(xr(1), xr(2), .true., width)
   if (titled) then
      ! the explicit titles at the axes' positions are the x tick labels (gnuplot's parallel axis names)
      if (allocated(self%xaxis%ticks)) deallocate(self%xaxis%ticks)
      allocate(self%xaxis%ticks(count([(len(self%series(k)%title) > 0 .and. .not. self%series(k)%title_auto, &
                                        k = 1_I4P, n)])))
      t = 0_I4P
      do k = 1_I4P, n
         if (len(self%series(k)%title) == 0 .or. self%series(k)%title_auto) cycle
         t = t + 1_I4P
         self%xaxis%ticks(t)%value = pos(k)
         self%xaxis%ticks(t)%major = .true.
         self%xaxis%ticks(t)%label = self%series(k)%title
         self%xaxis%ticks(t)%sup = ''
      enddo
   endif
   ! no y, x2, y2 axes: each parallel axis has its own scale and ticks (`set paxis`)
   if (allocated(self%yaxis%ticks)) deallocate(self%yaxis%ticks)
   allocate(self%yaxis%ticks(0))
   self%x2_active = .false.
   self%y2_active = .false.
   area = place_plot_area(self, backend, x0, y0, width, height, font_size, 0.0_R8P)
   call draw_frame(self, backend, area, x0, y0, x0 + width, font_size)
   call draw_parallel(self, backend, area, font_size, xrange=xr)
   endsubroutine render_parallel


   subroutine draw_parallel(self, backend, box, font_size, xrange)
   !< A parallel axis plot in the box (left, right, top, bottom) [px], as gnuplot: a vertical axis per series at its
   !< number (or `at`), the x range one unit beyond the first and last, each axis scaled on its own (`set paxis`) and
   !< titled below by its series; a line per row across the axes, in the first series' style; the frame around.
   class(axes_state),    intent(in)    :: self      !< Panel.
   class(backend_object), intent(inout) :: backend   !< Output device.
   real(R8P),             intent(in)    :: box(4)    !< Box: left, right, top, bottom [px].
   real(R8P),             intent(in)    :: font_size !< Font size [px].
   real(R8P),             intent(in), optional :: xrange(2) !< x range of gnuplot's 2D layout (render_parallel): the
                                                            !< box is the plot area, the frame and the axes' names
                                                            !< are draw_frame's (its border and x tick labels).
   type(axis_object), allocatable       :: axes(:)   !< Axes.
   real(R8P), allocatable               :: pos(:)    !< Axis positions [px].
   real(R8P), allocatable               :: lx(:)     !< Row line abscissae [px].
   real(R8P), allocatable               :: ly(:)     !< Row line ordinates [px].
   real(R8P)                            :: area(4)   !< Plot area: left, right, top, bottom [px].
   real(R8P)                            :: xlo       !< x range start.
   real(R8P)                            :: xhi       !< x range end.
   real(R8P)                            :: p         !< Tick ordinate [px].
   real(R8P)                            :: cc(5)     !< The device's character cell (char_cell) [px].
   integer(I4P)                         :: n         !< Axes.
   integer(I4P)                         :: m         !< Rows.
   integer(I4P)                         :: k         !< Axis counter.
   integer(I4P)                         :: j         !< Row counter.
   integer(I4P)                         :: t         !< Tick counter.
   real(R8P)                            :: dlo       !< Smallest value of an axis.
   real(R8P)                            :: dhi       !< Largest value of an axis.

   cc = backend%char_cell(font_size)
   n = size(self%series, kind=I4P)
   if (present(xrange)) then
      area = box
   else
      area = [box(1) + 4.0_R8P * font_size, box(2) - 2.0_R8P * font_size, box(3) + 0.5_R8P * font_size, &
              box(4) - LINE_HEIGHT * font_size - GAP]
   endif
   allocate(axes(n), pos(n))
   m = 0_I4P
   do k = 1_I4P, n
      axes(k) = parallel_axis(self, k, area(4) - area(3))
      associate(series => self%series(k))
         pos(k) = real(k, R8P)
         if (series%at_set) pos(k) = series%at
         m = max(m, size(series%y, kind=I4P))
      endassociate
   enddo
   xlo = minval(pos) - 1.0_R8P
   xhi = maxval(pos) + 1.0_R8P
   if (present(xrange)) then
      xlo = xrange(1)
      xhi = xrange(2)
   endif
   pos = area(1) + (pos - xlo) / (xhi - xlo) * (area(2) - area(1))
   call backend%begin_group('fs-parallel')
   ! the frame, unless `unset border` (`set border 0`), as gnuplot (draw_frame's in gnuplot's layout)
   if (iand(self%border, 15_I4P) /= 0_I4P .and. .not. present(xrange)) &
      call backend%rect(area(1), area(3), area(2) - area(1), area(4) - area(3), FRAME_COLOR, 'none', 1.0_R8P)
   ! a line per row, broken at undefined values, clipped by the plot area (a value out of its axis' range runs to the
   ! plot's edge, as gnuplot's draw_clip_line: parallel.dem's reversed axis [50:*])
   call backend%begin_plot_area(area(1), area(3), area(2) - area(1), area(4) - area(3))
   associate(first => self%series(1))
      do j = 1_I4P, m
         allocate(lx(0), ly(0))
         do k = 1_I4P, n
            associate(series => self%series(k))
               if (j <= size(series%y)) then
                  if (ieee_is_finite(series%y(j))) then
                     lx = [lx, (pos(k) - area(1)) / (area(2) - area(1))]
                     ly = [ly, axes(k)%to_unit(series%y(j))]
                     cycle
                  endif
               endif
            endassociate
            if (size(lx) > 1) call backend%data_polyline(lx, ly, row_color(j), first%style%linewidth, &
                                                         first%style%dasharray(self%dashes))
            deallocate(lx, ly)
            allocate(lx(0), ly(0))
         enddo
         if (size(lx) > 1) call backend%data_polyline(lx, ly, row_color(j), first%style%linewidth, &
                                                      first%style%dasharray(self%dashes))
         deallocate(lx, ly)
      enddo
   endassociate
   call backend%end_plot_area
   ! the axes over the lines, as gnuplot's front parallel axis style
   do k = 1_I4P, n
      ! as gnuplot: the axis line and its ticks over the extent of its values (its range the scale)
      associate(y => self%series(k)%y)
         dlo = huge(1.0_R8P)
         dhi = -huge(1.0_R8P)
         do j = 1_I4P, size(y, kind=I4P)
            if (.not. axes(k)%accepts(y(j))) cycle
            dlo = min(dlo, y(j))
            dhi = max(dhi, y(j))
         enddo
      endassociate
      if (dlo > dhi) cycle
      ! the axis over its data, within the plot (a range set narrower than the data cuts it at the plot's edge)
      call backend%polyline([pos(k), pos(k)], area(4) - max(0.0_R8P, min(1.0_R8P, axes(k)%to_unit([dlo, dhi]))) * &
                            (area(4) - area(3)), FRAME_COLOR, 2.0_R8P, '')
      do t = 1_I4P, size(axes(k)%ticks, kind=I4P)
         if (axes(k)%ticks(t)%value < dlo - 1.0e-9_R8P * abs(dhi - dlo) .or. &
             axes(k)%ticks(t)%value > dhi + 1.0e-9_R8P * abs(dhi - dlo)) cycle
         if (axes(k)%to_unit(axes(k)%ticks(t)%value) < -1.0e-9_R8P .or. &
             axes(k)%to_unit(axes(k)%ticks(t)%value) > 1.0_R8P + 1.0e-9_R8P) cycle
         p = area(4) - axes(k)%to_unit(axes(k)%ticks(t)%value) * (area(4) - area(3))
         call backend%polyline([pos(k), pos(k) + merge(TICK_MAJOR, TICK_MINOR, axes(k)%ticks(t)%major)], [p, p], &
                               FRAME_COLOR, 1.0_R8P, '')
         ! gnuplot's parallel axis labels (probed at fonts 8, 12, 24): 1.5 v_char left of the axis, centred unless
         ! justified (`left` starts there, `right` ends there), moved by the `offset` in h_char and v_char; a text device
         ! keeps them a gap left of the axis, right aligned, in its rows
         if (.not. axes(k)%ticks(t)%major) cycle
         if (backend%row_height() > 0.0_R8P) then
            call backend%text(pos(k) - GAP, p + 0.35_R8P * font_size, axes(k)%ticks(t)%label, 'end', &
                              sup=axes(k)%ticks(t)%sup)
         else
            call backend%text(pos(k) - 1.5_R8P * cc(1) + axes(k)%tics%offset(1) * cc(2), &
                              p + 0.35_R8P * font_size - axes(k)%tics%offset(2) * cc(1), axes(k)%ticks(t)%label, &
                              trim(paxis_anchor(axes(k)%tics%justify)), sup=axes(k)%ticks(t)%sup)
         endif
      enddo
      associate(series => self%series(k))
         ! named by an explicit title (a script's automatic title names no axis, as gnuplot); in gnuplot's layout the
         ! names are the x tick labels
         if (len(series%title) > 0 .and. .not. series%title_auto .and. .not. present(xrange)) &
            call backend%text(pos(k), area(4) + GAP + font_size, series%title, 'middle')
      endassociate
   enddo
   call backend%end_group
   contains
      function row_color(row) result(color)
      !< Color of the line of `row`: its own (`lc variable` of the first item, gnuplot's), else the first item's.
      integer(I4P), intent(in)      :: row   !< Row.
      character(len=:), allocatable :: color !< Color.

      color = trim(self%series(1)%style%color)
      if (allocated(self%series(1)%colors)) then
         if (row <= size(self%series(1)%colors)) color = trim(self%series(1)%colors(row))
      endif
      ! lc palette z: the palette color of the row's z over the z range (a panel chart has no color axis)
      if (self%series(1)%palette_mode == 1_I4P .and. allocated(self%series(1)%zvalues)) then
         associate(z => self%series(1)%zvalues)
            if (row <= size(z)) then
               if (ieee_is_finite(z(row))) then
                  block
                     real(R8P) :: lo !< Smallest z.
                     real(R8P) :: hi !< Largest z.

                     lo = minval(z, mask=ieee_is_finite(z))
                     hi = maxval(z, mask=ieee_is_finite(z))
                     if (hi > lo) then
                        color = trim(hex_color(self%palette%rgb((z(row) - lo) / (hi - lo))))
                     else
                        color = trim(hex_color(self%palette%rgb(0.0_R8P)))
                     endif
                  endblock
               endif
            endif
         endassociate
      endif
      endfunction row_color
   endsubroutine draw_parallel


   pure function paxis_anchor(justify) result(anchor)
   !< Text anchor of a parallel axis' tick labels by their justification (`set paxis N tics left|right|center`):
   !< centred by default, as gnuplot's.
   character(len=*), intent(in) :: justify !< Justification.
   character(len=6)             :: anchor  !< `start`, `end` or `middle`.

   select case (trim(justify))
   case ('left')
      anchor = 'start'
   case ('right')
      anchor = 'end'
   case default
      anchor = 'middle'
   endselect
   endfunction paxis_anchor


   subroutine draw_spider(self, backend, box, font_size)
   !< A spider plot in the box (left, right, top, bottom) [px], as gnuplot: a radial axis per series, the first up, the
   !< others clockwise, each scaled on its own (`set paxis`, the smallest value at the centre by default) and labelled
   !< outside by its series title, else by `set paxis N label`; the web (`set grid spiderplot`) at the ticks of axis 1; a
   !< polygon per row in its linetype color and the spider plot style, named in the key by the `key(N)` column.
   class(axes_state),    intent(in)    :: self      !< Panel.
   class(backend_object), intent(inout) :: backend   !< Output device.
   real(R8P),             intent(in)    :: box(4)    !< Box: left, right, top, bottom [px].
   real(R8P),             intent(in)    :: font_size !< Font size [px].
   real(R8P), parameter                 :: DEG = 4.0_R8P * atan(1.0_R8P) / 180.0_R8P !< Degrees to radians.
   type(axis_object), allocatable       :: axes(:)   !< Axes.
   character(len=:), allocatable        :: names(:)  !< Row names.
   character(len=:), allocatable        :: colors(:) !< Row colors.
   character(len=:), allocatable        :: label     !< Axis label.
   real(R8P), allocatable               :: rx(:)     !< Polygon abscissae [px].
   real(R8P), allocatable               :: ry(:)     !< Polygon ordinates [px].
   real(R8P)                            :: key_width !< Key width [px].
   real(R8P)                            :: radius    !< Axis length [px].
   real(R8P)                            :: c(2)      !< Centre [px].
   real(R8P)                            :: a         !< Axis angle [rad].
   real(R8P)                            :: f         !< Radial fraction.
   integer(I4P)                         :: n         !< Axes.
   integer(I4P)                         :: m         !< Rows.
   integer(I4P)                         :: k         !< Axis counter.
   integer(I4P)                         :: j         !< Row counter.
   integer(I4P)                         :: t         !< Tick counter.
   integer(I4P), allocatable            :: spoke(:)  !< Spoke of each series (its place in its group), 0 for none.
   integer(I4P)                         :: s         !< Series counter.
   integer(I4P)                         :: g         !< Group counter.
   integer(I4P)                         :: lead      !< First series of a group.
   integer(I4P)                         :: first     !< First series of the first group.

   ! the spokes: the series of each group (gnuplot `newspiderplot`) in order from the first axis; as many axes as
   ! the first group has series; key entries (`keyentry with spiderplot`) have none
   allocate(spoke(size(self%series)))
   spoke = 0_I4P
   first = 0_I4P
   do s = 1_I4P, size(self%series, kind=I4P)
      if (self%series(s)%spider_key) cycle
      if (first == 0_I4P) first = s
      spoke(s) = 1_I4P + count(.not. self%series(1:s - 1)%spider_key .and. &
                               self%series(1:s - 1)%spider_group == self%series(s)%spider_group)
   enddo
   n = 0_I4P
   if (first > 0_I4P) n = count(spoke > 0_I4P .and. self%series%spider_group == self%series(first)%spider_group)
   where (spoke > n) spoke = 0_I4P
   if (n == 0_I4P) return
   m = 0_I4P
   do s = 1_I4P, size(self%series, kind=I4P)
      if (spoke(s) > 0_I4P) m = max(m, size(self%series(s)%y, kind=I4P))
   enddo
   allocate(character(len=64) :: names(0))
   associate(lead_series => self%series(first))
      if (allocated(lead_series%texts)) names = lead_series%texts
   endassociate
   allocate(character(len=16) :: colors(m))
   do j = 1_I4P, m
      colors(j) = default_color(j, self%linecolors)
   enddo
   ! the key entries, after the row names
   do s = 1_I4P, size(self%series, kind=I4P)
      if (.not. self%series(s)%spider_key) cycle
      if (.not. allocated(self%series(s)%title)) cycle
      if (len(self%series(s)%title) == 0) cycle
      block
         character(len=64), allocatable :: more(:)  !< Names.
         character(len=16), allocatable :: tints(:) !< Colors.

         allocate(more(size(names) + 1), tints(size(names) + 1))
         more(1:size(names)) = names
         more(size(more)) = self%series(s)%title
         tints(1:min(size(names), size(colors))) = colors(1:min(size(names), size(colors)))
         tints(size(tints)) = trim(self%series(s)%style%color)
         if (size(colors) < size(names)) then
            do j = size(colors, kind=I4P) + 1_I4P, size(names, kind=I4P)
               tints(j) = default_color(j, self%linecolors)
            enddo
         endif
         deallocate(names, colors)
         allocate(character(len=64) :: names(size(more)))
         allocate(character(len=16) :: colors(max(m, size(more))))
         names = more
         do j = 1_I4P, size(colors, kind=I4P)
            colors(j) = default_color(j, self%linecolors)
         enddo
         colors(1:size(tints)) = tints
      endblock
   enddo
   key_width = 0.0_R8P
   if (self%key .and. size(names) > 0) key_width = chart_key_width(backend, names, font_size)
   radius = 0.4_R8P * min(box(2) - box(1) - key_width, box(4) - box(3) - 2.0_R8P * LINE_HEIGHT * font_size)
   c = [0.5_R8P * (box(1) + box(2) - key_width), 0.5_R8P * (box(3) + box(4))]
   allocate(axes(n), rx(n), ry(n))
   do k = 1_I4P, n
      axes(k) = parallel_axis(self, k, radius, members=pack([(s, s = 1_I4P, size(self%series, kind=I4P))], spoke == k))
   enddo
   call backend%begin_group('fs-spider')
   ! the web at the ticks of the first axis
   if (self%grid_spider) then
      do t = 1_I4P, size(axes(1)%ticks, kind=I4P)
         if (.not. axes(1)%ticks(t)%major) cycle
         f = axes(1)%to_unit(axes(1)%ticks(t)%value)
         if (f <= 0.0_R8P .or. f > 1.0_R8P + 1.0e-9_R8P) cycle
         do k = 1_I4P, n
            a = angle(k)
            rx(k) = c(1) + f * radius * cos(a)
            ry(k) = c(2) - f * radius * sin(a)
         enddo
         call backend%polyline([rx, rx(1)], [ry, ry(1)], GRID_COLOR, 0.5_R8P, GRID_DASHES)
      enddo
   endif
   ! a polygon per row of each group, an undefined value at the centre; the color and width of the group's first
   ! item if given (else the row linetype and the style's), as gnuplot
   do g = minval(self%series%spider_group), maxval(self%series%spider_group)
      lead = 0_I4P
      do s = 1_I4P, size(self%series, kind=I4P)
         if (spoke(s) > 0_I4P .and. self%series(s)%spider_group == g) then
            lead = s
            exit
         endif
      enddo
      if (lead == 0_I4P) cycle
      do j = 1_I4P, m
         if (.not. any(spoke > 0_I4P .and. self%series%spider_group == g .and. row_count() >= j)) exit
         do k = 1_I4P, n
            a = angle(k)
            f = 0.0_R8P
            do s = 1_I4P, size(self%series, kind=I4P)
               if (spoke(s) /= k .or. self%series(s)%spider_group /= g) cycle
               associate(series => self%series(s))
                  if (j <= size(series%y)) then
                     if (ieee_is_finite(series%y(j))) f = min(1.0_R8P, max(0.0_R8P, axes(k)%to_unit(series%y(j))))
                  endif
               endassociate
               exit
            enddo
            rx(k) = c(1) + f * radius * cos(a)
            ry(k) = c(2) - f * radius * sin(a)
         enddo
         block
            character(len=:), allocatable :: tint   !< Polygon color.
            character(len=:), allocatable :: inside !< Fill color, `none` for none.
            character(len=:), allocatable :: edge   !< Border color, `none` for none.
            real(R8P)                     :: width  !< Border width [px].

            tint = polygon_color(lead, j)
            inside = 'none'
            edge = 'none'
            if (self%spider_style%fill /= FILL_EMPTY) inside = tint
            if (self%spider_style%border .or. self%spider_style%fill == FILL_EMPTY) edge = tint
            width = max(1.0_R8P, self%spider_style%linewidth)
            if (self%series(lead)%spider_lw > 0.0_R8P) width = self%series(lead)%spider_lw
            call backend%polygon(rx, ry, inside, self%spider_style%density, edge, width)
            if (self%spider_style%pointtype >= 0_I4P) &
               call backend%dots(rx, ry, tint, self%spider_style%point_diameter(), pt=self%spider_style%pointtype)
         endblock
      enddo
   enddo
   ! the axes over the polygons, their ticks and labels
   do k = 1_I4P, n
      a = angle(k)
      call backend%polyline([c(1), c(1) + radius * cos(a)], [c(2), c(2) - radius * sin(a)], FRAME_COLOR, 2.0_R8P, '')
      do t = 1_I4P, size(axes(k)%ticks, kind=I4P)
         f = axes(k)%to_unit(axes(k)%ticks(t)%value)
         if (f < -1.0e-9_R8P .or. f > 1.0_R8P + 1.0e-9_R8P) cycle
         associate(px => c(1) + f * radius * cos(a), py => c(2) - f * radius * sin(a), &
                   l => merge(TICK_MAJOR, TICK_MINOR, axes(k)%ticks(t)%major))
            call backend%polyline([px - 0.5_R8P * l * sin(a), px + 0.5_R8P * l * sin(a)], &
                                  [py - 0.5_R8P * l * cos(a), py + 0.5_R8P * l * cos(a)], FRAME_COLOR, 1.0_R8P, '')
            ! no label at the centre, shared by the axes
            if (axes(k)%ticks(t)%major .and. f > 1.0e-9_R8P) call backend%text(px + GAP * sin(a) + 0.3_R8P * font_size, &
                                                          py + GAP * cos(a) + 0.35_R8P * font_size, &
                                                          axes(k)%ticks(t)%label, 'start', sup=axes(k)%ticks(t)%sup)
         endassociate
      enddo
      ! the item title (of the first group) overrides the axis label, as gnuplot
      label = ''
      if (allocated(self%paxes)) then
         if (k <= size(self%paxes)) then
            if (allocated(self%paxes(k)%label)) label = self%paxes(k)%label
         endif
      endif
      do s = 1_I4P, size(self%series, kind=I4P)
         if (spoke(s) /= k .or. self%series(s)%spider_group /= self%series(first)%spider_group) cycle
         if (allocated(self%series(s)%title)) then
            if (len(self%series(s)%title) > 0) label = self%series(s)%title
         endif
         exit
      enddo
      if (len(label) > 0) call backend%text(c(1) + 1.12_R8P * radius * cos(a), &
                                            c(2) - 1.12_R8P * radius * sin(a) + 0.35_R8P * font_size, label, &
                                            merge('start ', merge('end   ', 'middle', cos(a) < -0.2_R8P), cos(a) > 0.2_R8P))
   enddo
   if (self%key .and. size(names) > 0) &
      call chart_key(backend, box(2), box(3), names, colors(1:size(names)), self%spider_style%density, font_size)
   call backend%end_group
   contains
      pure function angle(axis) result(rad)
      !< Page angle of the axis `axis`: the first up, the others clockwise [rad].
      integer(I4P), intent(in) :: axis !< Axis number.
      real(R8P)                :: rad  !< Angle [rad].

      rad = (90.0_R8P - 360.0_R8P * real(axis - 1_I4P, R8P) / real(n, R8P)) * DEG
      endfunction angle

      function polygon_color(lead, row) result(tint)
      !< Color of the polygon of `row` of the group led by series `lead`: its color if given, else the row's linetype.
      integer(I4P), intent(in)      :: lead !< First series of the group.
      integer(I4P), intent(in)      :: row  !< Row.
      character(len=:), allocatable :: tint !< Color.

      if (len_trim(self%series(lead)%spider_color) > 0) then
         tint = trim(self%series(lead)%spider_color)
      else
         tint = trim(default_color(row, self%linecolors))
      endif
      endfunction polygon_color

      elemental function row_count_of(series) result(rows)
      !< Rows of a series.
      type(series_object), intent(in) :: series !< Series.
      integer(I4P)                    :: rows   !< Rows.

      rows = 0_I4P
      if (allocated(series%y)) rows = size(series%y, kind=I4P)
      endfunction row_count_of

      function row_count() result(rows)
      !< Rows of each series of the panel.
      integer(I4P), allocatable :: rows(:) !< Rows.

      rows = row_count_of(self%series)
      endfunction row_count
   endsubroutine draw_spider

endmodule foresight_axes_draw
