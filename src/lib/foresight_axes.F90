!< foresight_axes, a plot panel: the axes, the plotted series, the key and the decorations.
module foresight_axes
!< foresight_axes, a plot panel: the axes, the plotted series, the key and the decorations.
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
use foresight_style, only : style_name, STYLE_NAMES, dash_table, default_color, fill_style, FILL_EMPTY, FILL_PATTERN, &
   FILL_SOLID, style_object, &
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
use foresight_axes_layout
use foresight_axes_draw
use foresight_axes_3d

implicit none
private
public :: axes_object
public :: surface_contours
public :: contour_label
public :: MAX_LINETYPES
public :: colorbox_object
public :: colormap_object
public :: axes_names
public :: boxplot_style
public :: paxis_object
public :: boxplot_words
public :: curve_words
public :: head_words
public :: spider_words
public :: label_words
public :: key_position
public :: panels_alt_text
public :: polar_series
public :: wall_polygon
public :: readout_position
public :: POLAR_STYLES
public :: push

interface push
   !< Append an item through a temporary: nvfortran 26.9 corrupts `list = [list, item]` (and any `list = f(list)`)
   !< when the items hold deferred-length characters.
   module procedure push_axes
endinterface push

type, extends(axes_state) :: axes_object
   !< Plot panel (extends `axes_state` with no added data components).
   contains
      procedure, pass(self) :: add_series !< Add a data series.
      procedure, pass(self) :: render     !< Render the panel.
endtype axes_object

contains
   subroutine ellipse_shapes(series, x, y, bad, angle, major, minor)
   !< Ellipse diameters and angles of `series` at (`x`, `y`): `major` alone for both diameters, a negative one (or none)
   !< for the default size; the extents of the sized ones widen the autoscale; `bad` the error, empty if none. A module
   !< procedure: as an internal one of add_series, reading its optional dummies, nvfortran 26.9 filled the diameters
   !< with garbage once a module it uses changed (foresight_mathlib, 2026-11-24).
   type(series_object),           intent(inout)        :: series   !< Series.
   real(R8P),                     intent(in)           :: x(:)     !< Abscissae.
   real(R8P),                     intent(in)           :: y(:)     !< Ordinates.
   character(len=:), allocatable, intent(out)          :: bad      !< Error, empty if none.
   real(R8P),                     intent(in), optional :: angle(:) !< Angles [deg].
   real(R8P),                     intent(in), optional :: major(:) !< Major diameters [x units].
   real(R8P),                     intent(in), optional :: minor(:) !< Minor diameters [y units].
   real(R8P) :: a  !< Semi-major axis.
   real(R8P) :: b  !< Semi-minor axis.
   real(R8P) :: c  !< Angle cosine.
   real(R8P) :: sn !< Angle sine.
   integer(I4P) :: i !< Point counter.

   bad = ''
   allocate(series%shape(3, size(x)))
   series%shape = ieee_value(1.0_R8P, ieee_quiet_nan)
   series%shape(3, :) = 0.0_R8P
   if (present(angle)) then
      if (size(angle) /= size(x)) then
         bad = 'angle and x have different sizes'
         return
      endif
      series%shape(3, :) = angle
   endif
   if (present(minor) .and. .not. present(major)) then
      bad = 'ellipses take minor with major'
      return
   endif
   if (.not. present(major)) return
   if (size(major) /= size(x)) then
      bad = 'major and x have different sizes'
      return
   endif
   series%shape(1, :) = major
   series%shape(2, :) = major
   if (present(minor)) then
      if (size(minor) /= size(x)) then
         bad = 'minor and x have different sizes'
         return
      endif
      series%shape(2, :) = minor
   endif
   allocate(series%xlow(size(x)), series%xhigh(size(x)), series%ylow(size(x)), series%yhigh(size(x)))
   do i = 1_I4P, size(x, kind=I4P)
      ! a negative (or undefined) diameter: the default size, out of the autoscale
      if (.not. (ieee_is_finite(series%shape(1, i)) .and. ieee_is_finite(series%shape(2, i)) .and. &
                 ieee_is_finite(series%shape(3, i)))) then
         series%shape(1:2, i) = ieee_value(1.0_R8P, ieee_quiet_nan)
         if (.not. ieee_is_finite(series%shape(3, i))) series%shape(3, i) = 0.0_R8P
      elseif (series%shape(1, i) < 0.0_R8P .or. series%shape(2, i) < 0.0_R8P) then
         series%shape(1:2, i) = ieee_value(1.0_R8P, ieee_quiet_nan)
      endif
      if (.not. ieee_is_finite(series%shape(1, i))) then
         series%xlow(i) = series%shape(1, i)
         series%xhigh(i) = series%shape(1, i)
         series%ylow(i) = series%shape(1, i)
         series%yhigh(i) = series%shape(1, i)
         cycle
      endif
      a = 0.5_R8P * series%shape(1, i)
      b = 0.5_R8P * series%shape(2, i)
      c = cos(series%shape(3, i) * (PI_R8 / 180.0_R8P))
      sn = sin(series%shape(3, i) * (PI_R8 / 180.0_R8P))
      ! the bounding box of the rotated ellipse (NaN for the default size: not counted)
      series%xlow(i) = x(i) - sqrt((a * c)**2 + (b * sn)**2)
      series%xhigh(i) = x(i) + sqrt((a * c)**2 + (b * sn)**2)
      series%ylow(i) = y(i) - sqrt((a * sn)**2 + (b * c)**2)
      series%yhigh(i) = y(i) + sqrt((a * sn)**2 + (b * c)**2)
   enddo
   endsubroutine ellipse_shapes


   subroutine add_series(self, x, y, title, with, lc, lw, dt, ps, xlow, xhigh, ylow, yhigh, axes, pt, format, width, &
                         base, fs, xlabels, z, radius, angles, donut, scale, linear, close, whiskerbars, factors, dx, dy, &
                         length, angle, major, minor, labels, label, head, origins, curve, channels, at, colors, &
                         palette_z, palette_cb, palette_frac)
   !< Add the series (`x`, `y`) with gnuplot-like style options; unset options take gnuplot defaults.
   !<
   !< The color from the palette, as gnuplot `lc palette`: `palette_z` maps a value per point over the color axis (`z`,
   !< lines, points, linespoints and impulses; a segment takes the color of its end point, a point of undefined value
   !< is not drawn, nor the segment to it, but counts for the autoscale, as gnuplot), `palette_cb` one color axis value,
   !< `palette_frac` one fraction of the palette (0 to 1) for the whole
   !< series. The color axis then spans the `palette_z` values too, and the color box is drawn.
   !<
   !< Error bar styles need their bounds: `ylow`/`yhigh` for `yerrorbars`, `xlow`/`xhigh` for `xerrorbars`, all four for
   !< `xyerrorbars`. `axes` is gnuplot's `x1y1` (default), `x1y2`, `x2y1` or `x2y2`: `x2` the second x axis, `y2` the
   !< second y axis. A `readout` takes its `format`
   !< (`DEFAULT_READOUT_FORMAT` if absent) and only the color among the style options.
   !<
   !< `boxes` take the box widths `width` (NaN for the default), else the panel `boxwidth`, else touching boxes;
   !< `filledcurves` fill to the line y = `base`, between `ylow` and `y`, or the closed polygon of the points. `fs`
   !< (gnuplot fill style words, `'solid 0.5 noborder'`) overrides the panel fill of either; `histograms` take the fill
   !< too. `xlabels` are text labels of the abscissae (blank for none), replacing the x ticks.
   !<
   !< `boxerrorbars` are boxes (as `boxes`) with the y error bars `ylow`/`yhigh`; `boxxyerror` rectangles from `xlow` to
   !< `xhigh`, `ylow` to `yhigh`; `candlesticks` and `financebars` take `y` the opening (or box start), `ylow` the low,
   !< `yhigh` the high and `close` the closing (or box end) values, candlesticks a `width` (else `boxwidth`, else a few
   !< pixels) and `whiskerbars`. A `boxplot` takes the values `y` at the position `x(1)`, one box per level of `factors`
   !< if given (`separation` apart, named on the x axis), its width `width(1)` (else `boxwidth`, else 0.5); the
   !< statistics are computed here, with the panel `boxplot` style.
   !<
   !< `vectors` go from each point by `dx`, `dy`; `arrows` by `length` and `angle`; both with `head` words. `ellipses`
   !< take `major` (both diameters if alone), `minor` and `angle` (the default 5% x 3% of the plot without diameters);
   !< `polygons` close each NaN-separated run of points; `labels` write `labels` with the `label` options; `sectors`
   !< are the annular sectors from azimuth `x` and radius `y` by `angle` and `width`, about `origins`.
   class(axes_object), intent(inout)        :: self   !< Panel.
   real(R8P),          intent(in)           :: x(:)   !< Abscissae.
   real(R8P),          intent(in)           :: y(:)   !< Ordinates.
   character(len=*),   intent(in), optional :: title  !< Key title, empty or absent for none.
   character(len=*),   intent(in), optional :: with   !< Plotting style: `lines` (default), `points`, `linespoints`.
   character(len=*),   intent(in), optional :: lc     !< Line color (SVG color); default from the linetype colors.
   real(R8P),          intent(in), optional :: lw     !< Line width [px].
   integer(I4P),       intent(in), optional :: dt     !< Dash type, 1..5.
   real(R8P),          intent(in), optional :: ps     !< Point size scale factor.
   real(R8P),          intent(in), optional :: xlow(:)  !< Horizontal error bar starts.
   real(R8P),          intent(in), optional :: xhigh(:) !< Horizontal error bar ends.
   real(R8P),          intent(in), optional :: ylow(:)  !< Vertical error bar starts.
   real(R8P),          intent(in), optional :: yhigh(:) !< Vertical error bar ends.
   character(len=*),   intent(in), optional :: axes     !< Axes of the series: `x1y1`, `x1y2`, `x2y1` or `x2y2`.
   integer(I4P),       intent(in), optional :: pt       !< gnuplot point type: 0 a dot, 1.. the shapes.
   character(len=*),   intent(in), optional :: format   !< Readout format.
   real(R8P),          intent(in), optional :: width(:) !< Box widths.
   real(R8P),          intent(in), optional :: base     !< Baseline of a fill.
   character(len=*),   intent(in), optional :: fs       !< Fill style words.
   character(len=*),   intent(in), optional :: xlabels(:) !< Text labels of the abscissae.
   real(R8P),          intent(in), optional :: z(:,:)   !< Image values (column, row): `x` and `y` are then the pixel
                                                        !< centres, evenly spaced and increasing.
   real(R8P),          intent(in), optional :: radius(:) !< Circle radii [x units], NaN for the default.
   real(R8P),          intent(in), optional :: angles(:,:) !< Wedge start and end angles (2, point) [deg].
   real(R8P),          intent(in), optional :: donut    !< Pie hole, a fraction of the radius (0 to below 1).
   real(R8P),          intent(in), optional :: scale(2) !< Gauge scale: the values at the start and end of the sweep.
   logical,            intent(in), optional :: linear   !< Rose sectors with the radius (not the area) by value.
   real(R8P),          intent(in), optional :: close(:) !< Closing prices of candlesticks and finance bars (`y` the
                                                        !< opening ones), or the box ends of a box-and-whisker plot.
   real(R8P),          intent(in), optional :: whiskerbars !< Crossbars of the candlestick whiskers, a fraction of the
                                                           !< box width.
   character(len=*),   intent(in), optional :: factors(:) !< Factor level of each value of a boxplot.
   real(R8P),          intent(in), optional :: dx(:)     !< Vector extents along x.
   real(R8P),          intent(in), optional :: dy(:)     !< Vector extents along y.
   real(R8P),          intent(in), optional :: length(:) !< Arrow lengths (> 0 x units, in (-1, 0) plot width fraction).
   real(R8P),          intent(in), optional :: angle(:)  !< Arrow or ellipse angles, sector angular extents [the angle
                                                         !< unit for sectors, else deg].
   real(R8P),          intent(in), optional :: major(:)  !< Ellipse major diameters [x units].
   real(R8P),          intent(in), optional :: minor(:)  !< Ellipse minor diameters [y units].
   character(len=*),   intent(in), optional :: labels(:) !< Texts of `labels`.
   character(len=*),   intent(in), optional :: label     !< Label options: gnuplot `with labels` words.
   character(len=*),   intent(in), optional :: head      !< Arrowhead words: `head`, `heads`, `nohead`, `backhead`,
                                                         !< `filled`, `empty`, `nofilled`.
   real(R8P),          intent(in), optional :: origins(:,:) !< Sector centres (2, point), [0, 0] if absent.
   character(len=*),   intent(in), optional :: curve     !< Filled curve options: gnuplot `closed`, `x1`, `x2`,
                                                         !< `xy=X,Y`, `above`, `below` (with `base` or a band).
   real(R8P),          intent(in), optional :: channels(:,:,:) !< RGB image colors (4, column, row), 0 to 255: red,
                                                               !< green, blue, alpha; `z` then its red ones.
   real(R8P),          intent(in), optional :: at        !< Position of a parallel axis (its number if absent).
   character(len=*),   intent(in), optional :: colors(:) !< Color of each point (gnuplot `lc variable`).
   real(R8P),          intent(in), optional :: palette_z(:) !< Palette value of each point (gnuplot `lc palette z`).
   real(R8P),          intent(in), optional :: palette_cb   !< A color axis value (gnuplot `lc palette cb`).
   real(R8P),          intent(in), optional :: palette_frac !< A fraction of the palette (gnuplot `lc palette frac`).
   type(series_object)                      :: series !< New series.
   character(len=:), allocatable            :: bad    !< Unknown fill style word.
   character(len=:), allocatable            :: message !< Readout format problem.
   integer(I4P)                             :: k       !< Series counter.

   if (present(z)) then
      call add_image
      return
   endif
   if (size(x) /= size(y)) then
      call fail_axes(self, 'foresight: plot: x and y have different sizes')
      return
   endif
   if (present(axes)) then
      if (all(axes /= ['x1y1', 'x1y2', 'x2y1', 'x2y2'])) then
         call fail_axes(self, 'foresight: plot: axes must be x1y1, x1y2, x2y1 or x2y2, not "'//axes//'"')
         return
      endif
      series%x2 = axes(1:2) == 'x2'
      series%y2 = axes(3:4) == 'y2'
   endif
   if (.not. allocated(self%series)) allocate(self%series(0))
   series%x = x
   series%y = y
   series%title = ''
   if (present(title)) series%title = title
   if (present(with)) then
      block
         character(len=:), allocatable :: cname !< Canonical style name.

         cname = style_name(trim(adjustl(with)))
         if (cname == 'rgbimage' .or. cname == 'rgbalpha') then
            call fail_axes(self, 'foresight: plot: RGB images are plotted by figure%rgbimage')
            return
         elseif (len(cname) == 0) then
            call fail_axes(self, 'foresight: unsupported plotting style "'//trim(with)//'" (supported: '//STYLE_NAMES//')')
            return
         endif
         series%style%with = style_with(with)
      endblock
   endif
   series%style%color = default_color(size(self%series, kind=I4P) + 1_I4P + self%color_shift, self%linecolors)
   ! gnuplot `set pointsize`: the default point size (an item's own replaces it)
   series%style%pointsize = self%point_scale
   ! gnuplot `set linetype`: the defaults of the series' linetype
   k = size(self%series, kind=I4P) + 1_I4P + self%color_shift
   series%linetype = k
   if (k >= 1_I4P .and. k <= MAX_LINETYPES) then
      if (self%lt_lw(k) >= 0.0_R8P) series%style%linewidth = self%lt_lw(k)
      if (self%lt_dt(k) > 0_I4P) series%style%dashtype = self%lt_dt(k)
      if (self%lt_pt(k) >= -1_I4P) series%style%pointtype = self%lt_pt(k)
      if (self%lt_ps(k) >= 0.0_R8P) series%style%pointsize = self%lt_ps(k)
   endif
   if (present(lc)) series%style%color = lc
   if (present(lw)) series%style%linewidth = lw
   if (present(dt)) series%style%dashtype = dt
   if (present(ps)) series%style%pointsize = ps
   if (present(pt)) then
      if (pt < 0_I4P) then
         call fail_axes(self, 'foresight: plot: the point type must not be negative')
         return
      endif
      series%style%pointtype = pt
   endif
   if (series%style%with == WITH_READOUT) then
      if (present(lw) .or. present(dt) .or. present(ps) .or. present(pt) .or. present(axes)) then
         call fail_axes(self, 'foresight: plot: a readout takes lc only among the style options (no lw, dt, ps, pt, axes)')
         return
      endif
      series%format = DEFAULT_READOUT_FORMAT
      if (present(format)) series%format = format
      message = readout_check(series%format)
      if (len(message) > 0) then
         call fail_axes(self, 'foresight: plot: '//message)
         return
      endif
   elseif (series%style%with == WITH_GAUGE) then
      series%format = DEFAULT_READOUT_FORMAT
      if (present(format)) series%format = format
      message = readout_check(series%format)
      if (len(message) > 0) then
         call fail_axes(self, 'foresight: plot: '//message)
         return
      endif
      if (.not. present(scale)) then
         call fail_axes(self, 'foresight: plot: a gauge needs its scale, the values of its sweep ends')
         return
      endif
      if (.not. (scale(2) /= scale(1))) then
         call fail_axes(self, 'foresight: plot: the gauge scale ends must differ')
         return
      endif
      series%scale = scale
   elseif (present(format)) then
      call fail_axes(self, 'foresight: plot: format applies to readouts and gauges only')
      return
   endif
   ! the panel charts are alone in their panel: several gauges or radars side by side, one pie or rose
   if (size(self%series) > 0) then
      if (is_panel_chart(self%series(1)%style%with) .or. is_panel_chart(series%style%with)) then
         if (series%style%with /= self%series(1)%style%with .or. series%style%with == WITH_PIE .or. &
             series%style%with == WITH_ROSE) then
            call fail_axes(self, 'foresight: plot: a pie, gauge, radar, rose, parallel axis or '// &
               'spider plot is alone in its panel')
            return
         endif
      endif
   endif
   if (series%style%fills()) then
      series%style%fill = self%fill_default%fill
      series%style%density = self%fill_default%density
      series%style%border = self%fill_default%border
      series%style%segments = self%fill_default%segments
      ! the default pattern cycles over the patterned items of the panel, as gnuplot
      series%style%pattern = self%fill_default%pattern + &
                             count([(self%series(k)%style%fill == FILL_PATTERN, k = 1_I4P, size(self%series, kind=I4P))])
      if (allocated(self%fill_default%border_color)) series%style%border_color = self%fill_default%border_color
      if (present(fs)) then
         call fill_style(fs, series%style, bad)
         if (len(bad) > 0) then
            call fail_axes(self, 'foresight: plot: unsupported fill style "'//bad//'"')
            return
         endif
      endif
      if (any(series%style%with == [WITH_PIE, WITH_GAUGE, WITH_ROSE]) .and. series%style%fill == FILL_EMPTY) then
         ! a pie, a gauge, a rose are filled, as a filled curve
         series%style%fill = FILL_SOLID
         series%style%density = 1.0_R8P
      endif
   elseif (present(fs) .or. present(width) .or. present(base)) then
      call fail_axes(self, 'foresight: plot: fs, width and base apply to boxes and filledcurves only')
      return
   endif
   select case (series%style%with)
   case (WITH_BOXES)
      if (present(base) .or. present(ylow)) then
         call fail_axes(self, 'foresight: plot: boxes stand on y = 0 (no base, no ylow)')
         return
      endif
      if (present(width)) then
         if (size(width) /= size(x)) then
            call fail_axes(self, 'foresight: plot: width and x have different sizes')
            return
         endif
      endif
      call box_edges(series%xlow, series%xhigh)
      allocate(series%ylow(size(x)))
      series%ylow = 0.0_R8P
   case (WITH_CIRCLES)
      allocate(series%radius(size(x)))
      series%radius = ieee_value(1.0_R8P, ieee_quiet_nan)
      if (present(radius)) then
         if (size(radius) /= size(x)) then
            call fail_axes(self, 'foresight: plot: radius and x have different sizes')
            return
         endif
         series%radius = radius
         ! the circles widen the x autoscale, as gnuplot
         series%xlow = x - radius
         series%xhigh = x + radius
      endif
      if (present(angles)) then
         if (size(angles, 1) /= 2 .or. size(angles, 2) /= size(x)) then
            call fail_axes(self, 'foresight: plot: angles must be (2, size(x)): start and end of each wedge')
            return
         endif
         series%arcs = angles
      endif
   case (WITH_PIE)
      if (size(self%series) > 0) then
         call fail_axes(self, 'foresight: plot: a pie is alone in its panel')
         return
      endif
      if (any(y < 0.0_R8P)) then
         call fail_axes(self, 'foresight: plot: a pie needs non-negative values')
         return
      endif
      series%donut = 0.0_R8P
      if (present(donut)) then
         if (donut < 0.0_R8P .or. donut >= 1.0_R8P) then
            call fail_axes(self, 'foresight: plot: the donut hole is 0 to below 1')
            return
         endif
         series%donut = donut
      endif
      series%values = y
   case (WITH_ROSE)
      if (any(y < 0.0_R8P)) then
         call fail_axes(self, 'foresight: plot: a rose needs non-negative values')
         return
      endif
      series%values = y
      if (present(linear)) series%linear = linear
   case (WITH_IMPULSES)
      ! from y = 0, which the y autoscale includes, as gnuplot
      allocate(series%ylow(size(x)))
      series%ylow = 0.0_R8P
   case (WITH_HISTEPS)
      ! steps around the points from y = 0: their edges and 0 widen the autoscale, as the boxes ones
      call histep_edges(series%xlow, series%xhigh)
      allocate(series%ylow(size(x)))
      series%ylow = 0.0_R8P
   case (WITH_DOTS)
      series%style%pointtype = 0_I4P
   case (WITH_BOXERRORBARS)
      if (.not. (present(ylow) .and. present(yhigh))) then
         call fail_axes(self, 'foresight: plot: boxerrorbars need ylow and yhigh, the error bar ends')
         return
      endif
      if (size(ylow) /= size(x) .or. size(yhigh) /= size(x)) then
         call fail_axes(self, 'foresight: plot: ylow/yhigh sizes differ from x')
         return
      endif
      if (present(width)) then
         if (size(width) /= size(x)) then
            call fail_axes(self, 'foresight: plot: width and x have different sizes')
            return
         endif
      endif
      allocate(series%bounds(2, size(x)))
      series%bounds(1, :) = ylow
      series%bounds(2, :) = yhigh
      call box_edges(series%xlow, series%xhigh)
      allocate(series%ylow(size(x)))
      series%ylow = 0.0_R8P
   case (WITH_BOXXYERROR)
      if (.not. (present(xlow) .and. present(xhigh) .and. present(ylow) .and. present(yhigh))) then
         call fail_axes(self, 'foresight: plot: boxxyerror needs xlow, xhigh, ylow and yhigh')
         return
      endif
      if (size(xlow) /= size(x) .or. size(xhigh) /= size(x) .or. size(ylow) /= size(x) .or. size(yhigh) /= size(x)) then
         call fail_axes(self, 'foresight: plot: xlow/xhigh/ylow/yhigh sizes differ from x')
         return
      endif
      series%xlow = xlow
      series%xhigh = xhigh
      series%ylow = ylow
      series%yhigh = yhigh
   case (WITH_CANDLESTICKS, WITH_FINANCEBARS)
      if (.not. (present(ylow) .and. present(yhigh) .and. present(close))) then
         call fail_axes(self, 'foresight: plot: candlesticks and financebars need ylow (low), yhigh (high) and close')
         return
      endif
      if (size(ylow) /= size(x) .or. size(yhigh) /= size(x) .or. size(close) /= size(x)) then
         call fail_axes(self, 'foresight: plot: ylow/yhigh/close sizes differ from x')
         return
      endif
      allocate(series%bounds(2, size(x)))
      series%bounds(1, :) = y
      series%bounds(2, :) = close
      series%ylow = ylow
      series%yhigh = yhigh
      if (series%style%with == WITH_CANDLESTICKS) then
         if (present(width)) then
            if (size(width) /= size(x)) then
               call fail_axes(self, 'foresight: plot: width and x have different sizes')
               return
            endif
         endif
         ! a set width widens the x autoscale, the default one (pixels) does not, as gnuplot
         if (present(width) .or. self%boxwidth > 0.0_R8P) call box_edges(series%xlow, series%xhigh)
         if (present(whiskerbars)) then
            if (whiskerbars < 0.0_R8P) then
               call fail_axes(self, 'foresight: plot: whiskerbars must not be negative')
               return
            endif
            series%whiskerbars = whiskerbars
         endif
      endif
   case (WITH_BOXPLOT)
      call boxplot_stats
      if (len(bad) > 0) then
         call fail_axes(self, 'foresight: plot: '//bad)
         return
      endif
   case (WITH_VECTORS)
      if (.not. (present(dx) .and. present(dy))) then
         call fail_axes(self, 'foresight: plot: vectors need dx and dy')
         return
      endif
      if (size(dx) /= size(x) .or. size(dy) /= size(x)) then
         call fail_axes(self, 'foresight: plot: dx/dy sizes differ from x')
         return
      endif
      allocate(series%tips(2, size(x)))
      series%tips(1, :) = x + dx
      series%tips(2, :) = y + dy
   case (WITH_ARROWS)
      if (.not. (present(length) .and. present(angle))) then
         call fail_axes(self, 'foresight: plot: arrows need length and angle')
         return
      endif
      if (size(length) /= size(x) .or. size(angle) /= size(x)) then
         call fail_axes(self, 'foresight: plot: length/angle sizes differ from x')
         return
      endif
      allocate(series%tips(2, size(x)))
      series%tips(1, :) = length
      series%tips(2, :) = angle
   case (WITH_ELLIPSES)
      call ellipse_shapes(series, x, y, bad, angle, major, minor)
      if (len(bad) > 0) then
         call fail_axes(self, 'foresight: plot: '//bad)
         return
      endif
   case (WITH_LABELS)
      if (.not. present(labels)) then
         call fail_axes(self, 'foresight: plot: labels need their texts')
         return
      endif
      if (size(labels) /= size(x)) then
         call fail_axes(self, 'foresight: plot: labels and x have different sizes')
         return
      endif
      series%texts = labels
      if (present(label)) then
         call label_words(label, series, bad)
         if (len(bad) > 0) then
            call fail_axes(self, 'foresight: plot: label: '//bad)
            return
         endif
      endif
   case (WITH_SECTORS)
      call sector_vertices
      if (len(bad) > 0) then
         call fail_axes(self, 'foresight: plot: '//bad)
         return
      endif
   case (WITH_PARALLELAXES, WITH_SPIDERPLOT)
      ! an axis of the values of a column; the row names (spider plot key) as labels
      if (present(labels)) then
         if (size(labels) /= size(x)) then
            call fail_axes(self, 'foresight: plot: labels and x have different sizes')
            return
         endif
         series%texts = labels
      endif
      if (present(at)) then
         if (series%style%with /= WITH_PARALLELAXES) then
            call fail_axes(self, 'foresight: plot: at applies to parallelaxes only')
            return
         endif
         series%at = at
         series%at_set = .true.
      endif
   case (WITH_HISTOGRAMS)
      if (present(base) .or. present(width)) then
         call fail_axes(self, 'foresight: plot: histograms take no base nor width (set_boxwidth scales the bars)')
         return
      endif
      if (present(ylow) .neqv. present(yhigh)) then
         call fail_axes(self, 'foresight: plot: histogram error bars need ylow and yhigh')
         return
      endif
      if (present(ylow) .and. self%histogram_mode /= HIST_ERRORBARS) then
         call fail_axes(self, 'foresight: plot: histogram error bars (ylow, yhigh) need set_style_histogram("errorbars")')
         return
      endif
      if (present(ylow)) then
         if (size(ylow) /= size(y) .or. size(yhigh) /= size(y)) then
            call fail_axes(self, 'foresight: plot: ylow/yhigh sizes differ from y')
            return
         endif
         allocate(series%bounds(2, size(x)))
         series%bounds(1, :) = ylow
         series%bounds(2, :) = yhigh
      endif
      series%values = y
      series%hist_group = self%hist_group
      series%hist_at_set = self%hist_at_set
      series%hist_at = self%hist_at
      series%hist_title = ''
      if (allocated(self%hist_title)) series%hist_title = self%hist_title
      if (self%histogram_mode == HIST_COLUMNSTACKED .and. present(labels)) then
         ! the row names of a column stack (gnuplot `key(N)`): its key entries
         if (size(labels) /= size(x)) then
            call fail_axes(self, 'foresight: plot: labels and x have different sizes')
            return
         endif
         series%texts = labels
      endif
   case (WITH_FILLEDCURVES)
      ! gnuplot fills a curve even with an empty fill style; the border kept apart (`fill_edges`)
      if (series%style%fill == FILL_EMPTY) series%style%density = 1.0_R8P
      if (series%style%fill /= FILL_PATTERN) series%style%fill = FILL_SOLID
      series%fill_border = series%style%border
      series%style%border = .false.
      if (present(base) .and. present(ylow)) then
         call fail_axes(self, 'foresight: plot: a fill takes base or ylow, not both')
         return
      endif
      if (present(base)) then
         allocate(series%ylow(size(x)))
         series%ylow = base
      endif
      if (present(curve)) then
         call curve_words(curve, series, bad)
         if (len(bad) > 0) then
            call fail_axes(self, 'foresight: plot: filledcurves '//bad)
            return
         endif
         if (series%curve_to > 0_I4P .and. (present(base) .or. present(ylow))) then
            call fail_axes(self, 'foresight: plot: filledcurves x1, x2, xy= take no base nor ylow')
            return
         endif
         if (series%curve_side /= 0_I4P .and. .not. (present(base) .or. present(ylow))) then
            call fail_axes(self, 'foresight: plot: filledcurves above and below need a line (base) or a band (ylow)')
            return
         endif
      endif
   endselect
   if (present(curve) .and. series%style%with /= WITH_FILLEDCURVES) then
      call fail_axes(self, 'foresight: plot: curve applies to filledcurves only')
      return
   endif
   if (present(head)) then
      if (.not. any(series%style%with == [WITH_VECTORS, WITH_ARROWS])) then
         call fail_axes(self, 'foresight: plot: head applies to '// 'vectors and arrows only')
         return
      endif
      call head_words(head, series%head, series%head_filled, bad)
      if (len(bad) > 0) then
         call fail_axes(self, 'foresight: plot: head: '//bad)
         return
      endif
   endif
   if (present(label) .and. series%style%with /= WITH_LABELS) then
      call fail_axes(self, 'foresight: plot: label applies to labels only')
      return
   endif
   if (present(at) .and. series%style%with /= WITH_PARALLELAXES) then
      call fail_axes(self, 'foresight: plot: at applies to parallelaxes only')
      return
   endif
   if (present(close) .and. .not. any(series%style%with == [WITH_CANDLESTICKS, WITH_FINANCEBARS])) then
      call fail_axes(self, 'foresight: plot: close applies to candlesticks and financebars only')
      return
   endif
   if (present(factors) .and. series%style%with /= WITH_BOXPLOT) then
      call fail_axes(self, 'foresight: plot: factors apply to boxplots only')
      return
   endif
   if (series%style%draws_xbars()) then
      if (.not. (present(xlow) .and. present(xhigh))) then
         call fail_axes(self, 'foresight: plot: x error bars need xlow and xhigh')
         return
      endif
      if (size(xlow) /= size(x) .or. size(xhigh) /= size(x)) then
         call fail_axes(self, 'foresight: plot: xlow/xhigh sizes differ from x')
         return
      endif
      series%xlow = xlow
      series%xhigh = xhigh
   endif
   if (present(xlabels)) then
      if (size(xlabels) /= size(x)) then
         call fail_axes(self, 'foresight: plot: xlabels and x have different sizes')
         return
      endif
      series%xlabels = xlabels
   endif
   if (present(xlabels) .and. series%style%with == WITH_BOXPLOT) then
      call fail_axes(self, 'foresight: plot: a boxplot takes factors, not xlabels')
      return
   endif
   if (present(colors)) then
      if (size(colors) /= size(x)) then
         call fail_axes(self, 'foresight: plot: colors and x have different sizes')
         return
      endif
      if (.not. any(series%style%with == [WITH_LINES, WITH_POINTS, WITH_LINESPOINTS, WITH_IMPULSES, WITH_XERRORBARS, &
         WITH_YERRORBARS, WITH_XYERRORBARS, WITH_XERRORLINES, WITH_YERRORLINES, WITH_XYERRORLINES])) then
         call fail_axes(self, 'foresight: plot: colors (lc variable) apply to lines, points, linespoints, '// &
                        'impulses and the error bars')
         return
      endif
      allocate(series%colors(size(colors)))
      series%colors(:) = colors
      if (size(colors) > 0) series%style%color = colors(1) ! the key line sample: the first point's color (gnuplot)
   endif
   if (count([present(palette_z), present(palette_cb), present(palette_frac), present(colors)]) > 1) then
      call fail_axes(self, 'foresight: plot: one of colors, palette_z, palette_cb, palette_frac')
      return
   endif
   if (present(palette_z)) then
      if (size(palette_z) /= size(x)) then
         call fail_axes(self, 'foresight: plot: palette_z and x have different sizes')
         return
      endif
      if (.not. any(series%style%with == [WITH_LINES, WITH_POINTS, WITH_LINESPOINTS, WITH_IMPULSES])) then
         call fail_axes(self, 'foresight: plot: palette_z (lc palette z) applies to lines, points, linespoints and impulses')
         return
      endif
      series%palette_mode = 1_I4P
      series%zvalues = palette_z
   elseif (present(palette_cb) .or. present(palette_frac)) then
      if (any(series%style%with == [WITH_READOUT, WITH_GAUGE, WITH_PIE, WITH_RADAR, WITH_ROSE, WITH_PARALLELAXES, &
         WITH_SPIDERPLOT, WITH_LABELS])) then
         call fail_axes(self, 'foresight: plot: palette_cb and palette_frac do not apply to readouts, panel charts and labels')
         return
      endif
      series%palette_mode = merge(2_I4P, 3_I4P, present(palette_cb))
      if (present(palette_cb)) series%palette_value = palette_cb
      if (present(palette_frac)) series%palette_value = palette_frac
   endif
   if (series%style%with == WITH_FILLEDCURVES .and. present(ylow)) then
      if (size(ylow) /= size(y)) then
         call fail_axes(self, 'foresight: plot: ylow and y have different sizes')
         return
      endif
      series%ylow = ylow
   endif
   if (series%style%draws_ybars()) then
      if (.not. (present(ylow) .and. present(yhigh))) then
         call fail_axes(self, 'foresight: plot: y error bars need ylow and yhigh')
         return
      endif
      if (size(ylow) /= size(y) .or. size(yhigh) /= size(y)) then
         call fail_axes(self, 'foresight: plot: ylow/yhigh sizes differ from y')
         return
      endif
      series%ylow = ylow
      series%yhigh = yhigh
   endif
   if (self%polar .and. .not. polar_series(series)) then
      call fail_axes(self, 'foresight: plot: '//POLAR_STYLES)
      return
   endif
   call push(self%series, series)
   if (series%style%with == WITH_HISTOGRAMS) call layout_histograms(self%series, self%histogram_mode, &
                                                                     self%histogram_gap, self%boxwidth, &
                                                                     self%linecolors)
   contains

      subroutine sector_vertices
      !< The outline of each sector as a run of vertices (runs separated by NaN): the arc at the outer radius from the
      !< azimuth `x` over `angle`, back along the inner radius `y`. Angles in the panel angle unit, oriented by its
      !< theta origin and direction, as gnuplot. On a polar panel the vertices are theta:r, else x:y; there `origins` are
   !< the centres as theta:r points, the sectors drawn about them (gnuplot's sectors.dem).
      real(R8P), allocatable :: vx(:)  !< Vertex abscissae.
      real(R8P), allocatable :: vy(:)  !< Vertex ordinates.
      integer(I4P), allocatable :: vr(:) !< Data row of each vertex.
      real(R8P), allocatable :: vc(:,:) !< Centre of each vertex's sector (cartesian).
      real(R8P)              :: unit   !< Angle unit [rad].
      real(R8P)              :: t      !< Vertex azimuth [angle unit].
      real(R8P)              :: r      !< Vertex radius.
      real(R8P)              :: phi    !< Vertex page angle [rad].
      real(R8P)              :: c(2)   !< Centre.
      real(R8P)              :: dir    !< Theta direction: 1 counterclockwise, -1 clockwise.
      real(R8P)              :: page_x !< Vertex abscissa about the pole.
      real(R8P)              :: page_y !< Vertex ordinate about the pole.
      real(R8P)              :: nan    !< Separator.
      integer(I4P)           :: m      !< Arc steps.
      integer(I4P)           :: i      !< Sector counter.
      integer(I4P)           :: k      !< Vertex counter.
      integer(I4P)           :: side   !< Outer (1) and inner (2) arc.
      integer(I4P)           :: total  !< Total vertices across all valid sectors.
      integer(I4P)           :: pos    !< Current output vertex index.

      bad = ''
      if (.not. (present(angle) .and. present(width))) then
         bad = 'sectors need angle (the angular extents) and width (the annular widths)'
         return
      endif
      if (size(angle) /= size(x) .or. size(width) /= size(x)) then
         bad = 'angle/width sizes differ from x'
         return
      endif
      if (present(origins)) then
         if (size(origins, 1) /= 2 .or. size(origins, 2) /= size(x)) then
            bad = 'origins must be (2, size(x))'
            return
         endif
      endif
      unit = merge(PI_R8 / 180.0_R8P, 1.0_R8P, self%degrees)
      nan = ieee_value(1.0_R8P, ieee_quiet_nan)
      total = 0_I4P
      do i = 1_I4P, size(x, kind=I4P)
         if (.not. (ieee_is_finite(x(i)) .and. ieee_is_finite(y(i)) .and. ieee_is_finite(angle(i)) .and. &
                    ieee_is_finite(width(i)))) cycle
         m = max(1_I4P, ceiling(abs(angle(i) * unit) / (5.0_R8P * PI_R8 / 180.0_R8P), I4P))
         total = total + 2_I4P * (m + 1_I4P) + 1_I4P
      enddo
      allocate(vx(total), vy(total), vr(total), vc(2, total))
      pos = 0_I4P
      do i = 1_I4P, size(x, kind=I4P)
         if (.not. (ieee_is_finite(x(i)) .and. ieee_is_finite(y(i)) .and. ieee_is_finite(angle(i)) .and. &
                    ieee_is_finite(width(i)))) cycle
         c = 0.0_R8P
         if (present(origins)) c = origins(:, i)
         dir = merge(-1.0_R8P, 1.0_R8P, self%theta_clockwise)
         ! a polar panel: the centre given as theta:r, to the plane about the pole
         if (self%polar .and. present(origins)) then
            phi = (self%theta_origin * (PI_R8 / 180.0_R8P)) + dir * origins(1, i) * unit
            c = origins(2, i) * [cos(phi), sin(phi)]
         endif
         ! an arc vertex every 5 degrees at most
         m = max(1_I4P, ceiling(abs(angle(i) * unit) / (5.0_R8P * PI_R8 / 180.0_R8P), I4P))
         do side = 1_I4P, 2_I4P
            do k = 0_I4P, m
               if (side == 1_I4P) then
                  t = x(i) + angle(i) * real(k, R8P) / real(m, R8P)
                  r = y(i) + width(i)
               else
                  t = x(i) + angle(i) * real(m - k, R8P) / real(m, R8P)
                  r = y(i)
               endif
               pos = pos + 1_I4P
               if (self%polar .and. .not. present(origins)) then
                  vx(pos) = t
                  vy(pos) = r
               elseif (self%polar) then
                  ! about a centre off the pole: the vertex in the plane, back to theta:r
                  phi = (self%theta_origin * (PI_R8 / 180.0_R8P)) + dir * t * unit
                  page_x = c(1) + r * cos(phi)
                  page_y = c(2) + r * sin(phi)
                  vx(pos) = (atan2(page_y, page_x) - self%theta_origin * (PI_R8 / 180.0_R8P)) / (dir * unit)
                  vy(pos) = hypot(page_x, page_y)
               else
                  phi = (self%theta_origin * (PI_R8 / 180.0_R8P)) + merge(-1.0_R8P, 1.0_R8P, self%theta_clockwise) * &
                        t * unit
                  vx(pos) = c(1) + r * cos(phi)
                  vy(pos) = c(2) + r * sin(phi)
               endif
               vr(pos) = i
               vc(:, pos) = c
            enddo
         enddo
         pos = pos + 1_I4P
         vx(pos) = nan
         vy(pos) = nan
         vr(pos) = 0_I4P
         vc(:, pos) = [nan, nan]
      enddo
      series%x = vx
      series%y = vy
      ! the row of each vertex: per row colors (lc variable, lc palette z) given to its sector's vertices
      series%vertex_rows = vr
      if (.not. self%polar) series%vertex_centres = vc
      endsubroutine sector_vertices

      subroutine boxplot_stats
      !< The boxes of a boxplot from the values `y`: one per factor level (in order of appearance, or sorted), at
      !< x(1) + k * separation, each with its quartiles (`bounds`), median (`y`), whiskers (`ylow`, `yhigh`, the
      !< farthest values within the whisker range) and outliers, as gnuplot. A level of fewer than 4 values has no box.
      character(len=:), allocatable :: names(:) !< Factor levels.
      character(len=:), allocatable :: found(:) !< Factor levels found, the first `nf`.
      character(len=:), allocatable :: level    !< Current level.
      real(R8P), allocatable        :: v(:)     !< Values of a level, sorted.
      real(R8P), allocatable        :: cx(:)    !< Box centres.
      real(R8P)                     :: w        !< Box width.
      real(R8P)                     :: q(3)     !< Quartiles.
      real(R8P)                     :: lo       !< Lowest whisker limit.
      real(R8P)                     :: hi       !< Highest whisker limit.
      integer(I4P)                  :: nb       !< Boxes.
      integer(I4P)                  :: nf       !< Factor levels found.
      integer(I4P), allocatable     :: boxes(:) !< Level of each box drawn.
      real(R8P), allocatable        :: grown(:,:) !< Bounds or outliers, one more.
      integer(I4P)                  :: k        !< Box counter.
      integer(I4P)                  :: i        !< Value counter.
      integer(I4P)                  :: j        !< Sort counter.
      integer(I4P)                  :: e        !< Excluded values per side (fraction mode).
      logical                       :: named    !< Factor names shown.

      bad = ''
      if (size(x) == 0) then
         bad = 'a boxplot needs values'
         return
      endif
      if (present(width)) then
         if (size(width) /= size(x)) then
            bad = 'width and x have different sizes'
            return
         endif
      endif
      ! levels
      if (present(factors)) then
         if (size(factors) /= size(x)) then
            bad = 'factors and x have different sizes'
            return
         endif
         ! collected in a separate array: nvfortran 26.9 corrupts `names = [names, factors(i)]`
         allocate(character(len=len(factors)) :: found(size(factors)))
         nf = 0_I4P
         do i = 1_I4P, size(factors, kind=I4P)
            if (len_trim(factors(i)) == 0) cycle
            if (any(found(1_I4P:nf) == factors(i))) cycle
            nf = nf + 1_I4P
            found(nf) = factors(i)
         enddo
         names = found(1_I4P:nf)
         if (self%boxplot%sorted) then
            do i = 2_I4P, size(names, kind=I4P)
               level = names(i)
               j = i - 1_I4P
               do while (j >= 1_I4P)
                  if (llt(names(j), level) .or. names(j) == level) exit
                  names(j + 1_I4P) = names(j)
                  j = j - 1_I4P
               enddo
               names(j + 1_I4P) = level
            enddo
         endif
      else
         allocate(character(len=1) :: names(1))
         names(:) = ' '
      endif
      w = 0.5_R8P
      if (self%boxwidth > 0.0_R8P .and. .not. self%boxwidth_relative) w = self%boxwidth
      if (present(width)) then
         if (ieee_is_finite(width(1)) .and. width(1) > 0.0_R8P) w = width(1)
      endif
      nb = size(names, kind=I4P)
      allocate(cx(0))
      series%x = [real(R8P) ::]
      series%y = [real(R8P) ::]
      series%xlow = [real(R8P) ::]
      series%xhigh = [real(R8P) ::]
      series%ylow = [real(R8P) ::]
      series%yhigh = [real(R8P) ::]
      allocate(series%bounds(2, 0), series%outliers(2, 0))
      named = present(factors) .and. self%boxplot%labels /= 'off'
      allocate(boxes(0))
      do k = 1_I4P, nb
         ! explicit two-pass heap pack: avoids stack-allocated array temporaries on Intel ifx for large N
         block
            integer(I4P) :: nv, at
            nv = 0_I4P
            if (present(factors)) then
               do i = 1_I4P, size(y, kind=I4P)
                  if (factors(i) == names(k) .and. ieee_is_finite(y(i))) nv = nv + 1_I4P
               enddo
            else
               do i = 1_I4P, size(y, kind=I4P)
                  if (ieee_is_finite(y(i))) nv = nv + 1_I4P
               enddo
            endif
            if (allocated(v)) deallocate(v)
            allocate(v(nv))
            at = 0_I4P
            if (present(factors)) then
               do i = 1_I4P, size(y, kind=I4P)
                  if (factors(i) == names(k) .and. ieee_is_finite(y(i))) then
                     at = at + 1_I4P
                     v(at) = y(i)
                  endif
               enddo
            else
               do i = 1_I4P, size(y, kind=I4P)
                  if (ieee_is_finite(y(i))) then
                     at = at + 1_I4P
                     v(at) = y(i)
                  endif
               enddo
            endif
         endblock
         if (size(v) < 4) cycle
         call sort_r8(v)
         q = [quantile(v, 0.25_R8P), quantile(v, 0.5_R8P), quantile(v, 0.75_R8P)]
         if (self%boxplot%fraction > 0.0_R8P) then
            e = int(real(size(v), R8P) * (1.0_R8P - self%boxplot%fraction) * 0.5_R8P, I4P)
            lo = v(1 + e)
            hi = v(size(v) - e)
         else
            lo = q(1) - self%boxplot%range * (q(3) - q(1))
            hi = q(3) + self%boxplot%range * (q(3) - q(1))
            ! the whiskers end at data values (v is already sorted ascending: avoid mask stack temporaries)
            block
               real(R8P) :: lo_val, hi_val
               lo_val = v(size(v))
               hi_val = v(1)
               do i = 1_I4P, size(v, kind=I4P)
                  if (v(i) >= lo) then
                     lo_val = v(i)
                     exit
                  endif
               enddo
               do i = size(v, kind=I4P), 1_I4P, -1_I4P
                  if (v(i) <= hi) then
                     hi_val = v(i)
                     exit
                  endif
               enddo
               lo = lo_val
               hi = hi_val
            endblock
         endif
         cx = [cx, x(1) + real(k - 1_I4P, R8P) * self%boxplot%separation]
         series%x = [series%x, cx(size(cx))]
         series%y = [series%y, q(2)]
         ! the x autoscale reaches a box width beyond the box edges, as gnuplot; the box is the middle third
         series%xlow = [series%xlow, cx(size(cx)) - 1.5_R8P * w]
         series%xhigh = [series%xhigh, cx(size(cx)) + 1.5_R8P * w]
         series%ylow = [series%ylow, lo]
         series%yhigh = [series%yhigh, hi]
         ! grown into `grown`: nvfortran 26.9 -O2 zeroes `a = reshape([a, ...], ...)`
         grown = reshape([series%bounds, q(1), q(3)], [2, size(cx)])
         call move_alloc(grown, series%bounds)
         boxes = [boxes, k]
         if (self%boxplot%outliers) then
            block
               real(R8P), allocatable :: out_grown(:,:) !< Resized outliers array.
               integer(I4P)           :: nold           !< Prior outlier count.
               integer(I4P)           :: nadd           !< Outliers in this box.
               integer(I4P)           :: at             !< Output outlier cursor.

               nadd = 0_I4P
               do i = 1_I4P, size(v, kind=I4P)
                  if (v(i) < lo .or. v(i) > hi) nadd = nadd + 1_I4P
               enddo
               if (nadd > 0_I4P) then
                  nold = size(series%outliers, 2, kind=I4P)
                  allocate(out_grown(2, nold + nadd))
                  if (nold > 0_I4P) out_grown(:, 1:nold) = series%outliers(:, 1:nold)
                  at = nold
                  do i = 1_I4P, size(v, kind=I4P)
                     if (v(i) < lo .or. v(i) > hi) then
                        at = at + 1_I4P
                        out_grown(1, at) = cx(size(cx))
                        out_grown(2, at) = v(i)
                     endif
                  enddo
                  call move_alloc(out_grown, series%outliers)
               endif
            endblock
         endif
      enddo
      ! the levels of the boxes drawn, at once: nvfortran 26.9 corrupts the growth of a deferred-length character array
      if (named) series%xlabels = names(boxes)
      endsubroutine boxplot_stats

      pure function quantile(v, p) result(value)
      !< Quantile `p` of the sorted values `v`, as gnuplot's boxplot: the value of rank p n, the mean of ranks p n and
      !< p n + 1 when p n is a whole number.
      real(R8P), intent(in) :: v(:)  !< Sorted values.
      real(R8P), intent(in) :: p     !< Probability.
      real(R8P)             :: value !< Quantile.
      real(R8P)             :: m     !< Rank p n.
      integer(I4P)          :: r     !< Rank.

      m = p * real(size(v), R8P)
      r = ceiling(m, I4P)
      if (abs(m - real(nint(m), R8P)) < 1.0e-9_R8P) then
         r = nint(m, I4P)
         value = 0.5_R8P * (v(r) + v(min(r + 1_I4P, size(v, kind=I4P))))
      else
         value = v(r)
      endif
      endfunction quantile

      subroutine add_image
      !< The image of the values `z` at the pixel centres `x`, `y`: its pixel edges as `x` and `y` of the series.
      real(R8P) :: d(2) !< Pixel width and height.

      if (size(z, 1) /= size(x) .or. size(z, 2) /= size(y)) then
         call fail_axes(self, 'foresight: plot: an image needs size(z) = [size(x), size(y)]')
         return
      endif
      if (size(x) == 0 .or. size(y) == 0) then
         call fail_axes(self, 'foresight: plot: an image needs values')
         return
      endif
      call spacing_of(x, d(1))
      if (self%err_stat /= 0_I4P) return
      call spacing_of(y, d(2))
      if (self%err_stat /= 0_I4P) return
      if (.not. allocated(self%series)) allocate(self%series(0))
      series%style%with = WITH_IMAGE
      series%x = [x(1) - 0.5_R8P * d(1), x(size(x)) + 0.5_R8P * d(1)]
      series%y = [y(1) - 0.5_R8P * d(2), y(size(y)) + 0.5_R8P * d(2)]
      series%grid = z
      if (present(channels)) then
         if (size(channels, 1) /= 4 .or. size(channels, 2) /= size(z, 1) .or. size(channels, 3) /= size(z, 2)) then
            call fail_axes(self, 'foresight: plot: RGB image channels must be (4, columns, rows)')
            return
         endif
         series%channels = channels
      endif
      series%title = ''
      if (present(title)) series%title = title
      series%style%color = default_color(size(self%series, kind=I4P) + 1_I4P, self%linecolors)
      call push(self%series, series)
      endsubroutine add_image

      subroutine spacing_of(c, step)
      !< Spacing of the evenly spaced, increasing pixel centres `c` (1 for a single one).
      real(R8P), intent(in)  :: c(:) !< Pixel centres.
      real(R8P), intent(out) :: step !< Spacing.
      integer(I4P)           :: k    !< Counter.

      step = 1.0_R8P
      if (size(c) < 2) return
      step = (c(size(c)) - c(1)) / real(size(c) - 1, R8P)
      if (.not. step > 0.0_R8P) then
         call fail_axes(self, 'foresight: plot: the pixel centres of an image must increase')
         return
      endif
      do k = 2_I4P, size(c, kind=I4P)
         if (abs(c(k) - c(k - 1_I4P) - step) > 1.0e-6_R8P * step) then
            call fail_axes(self, 'foresight: plot: the pixel centres of an image must be evenly spaced (a regular grid)')
            return
         endif
      enddo
      endsubroutine spacing_of
      pure subroutine histep_edges(left, right)
      !< Edges of the steps of `histeps` (see `histep_edges_of`).
      real(R8P), allocatable, intent(out) :: left(:)  !< Left edges.
      real(R8P), allocatable, intent(out) :: right(:) !< Right edges.

      call histep_edges_of(x, left, right)
      endsubroutine histep_edges

      pure subroutine box_edges(left, right)
      !< Box edges (see `box_edges_of`), or the box's own `width` where given.
      real(R8P), allocatable, intent(out) :: left(:)  !< Left edges.
      real(R8P), allocatable, intent(out) :: right(:) !< Right edges.
      integer(I4P)                        :: i        !< Counter.

      call box_edges_of(x, self%boxwidth, self%boxwidth_relative, left, right)
      if (.not. present(width)) return
      do i = 1_I4P, size(x, kind=I4P)
         if (.not. ieee_is_finite(width(i))) cycle
         left(i) = x(i) - 0.5_R8P * width(i)
         right(i) = x(i) + 0.5_R8P * width(i)
      enddo
      endsubroutine box_edges
   endsubroutine add_series


   subroutine layout_histograms(all, mode, gap, boxwidth, linecolors)
   !< Bars of every histogram series of `all` from their `values`, group by group (gnuplot `newhistogram`): the first
   !< group from its rows (or `at`), each next one 2 rows after the last of the previous one (or `at`), as gnuplot.
   !< Within a group: clustered (and errorbars) side by side in each row, 1/(k + gap) wide for k series; stacked by row
   !< (positive values up from 0, negative ones down, each sign on its own stack); or one stack per series
   !< (columnstacked), its rows stacked, each row in its linetype color. A module procedure on the series array, not
   !< a binding: gfortran 16 corrupts the descriptor of `self%series` reached through the class dummy after its
   !< reallocation by `add_series`.
   type(series_object), intent(inout)        :: all(:)        !< Series of the panel.
   integer(I4P),        intent(in)           :: mode          !< HIST_CLUSTERED, HIST_ROWSTACKED, ...
   real(R8P),           intent(in)           :: gap           !< Gap between clusters [bar slots].
   real(R8P),           intent(in)           :: boxwidth      !< Bar width factor, 0 for 1.
   character(len=9),    intent(in), optional :: linecolors(:) !< Linetype colors (`set colorsequence`).
   real(R8P), allocatable             :: up(:)      !< Top of the positive stack of each row.
   real(R8P), allocatable             :: down(:)    !< Bottom of the negative stack of each row.
   real(R8P)                          :: slot       !< Clustered slot width.
   real(R8P)                          :: scale      !< Bar width factor.
   real(R8P)                          :: centre     !< Bar centre offset from its row.
   real(R8P)                          :: start      !< Start of the current group.
   real(R8P)                          :: last       !< Last row (or stack) of the previous group.
   real(R8P)                          :: rows       !< Last row of the group.
   integer(I4P)                       :: k          !< Histogram series of the group.
   integer(I4P)                       :: j          !< Histogram series counter in the group.
   integer(I4P)                       :: s          !< Series counter.
   integer(I4P)                       :: i          !< Row counter.
   integer(I4P)                       :: n          !< Rows.
   integer(I4P)                       :: g          !< Group.
   integer(I4P)                       :: first      !< First series of the group.
   logical                            :: started    !< A group laid out.

   scale = 1.0_R8P
   if (boxwidth > 0.0_R8P) scale = boxwidth
   started = .false.
   last = 0.0_R8P
   s = 1_I4P
   do while (s <= size(all, kind=I4P))
      if (all(s)%style%with /= WITH_HISTOGRAMS) then
         s = s + 1_I4P
         cycle
      endif
      ! the group of series s: its series, rows, start
      g = all(s)%hist_group
      first = s
      k = 0_I4P
      n = 0_I4P
      rows = 0.0_R8P
      do i = first, size(all, kind=I4P)
         if (all(i)%style%with /= WITH_HISTOGRAMS) cycle
         if (all(i)%hist_group /= g) cycle
         k = k + 1_I4P
         n = max(n, size(all(i)%values, kind=I4P))
         ! the rows as given, kept: the layout is redone at every histogram added
         if (.not. allocated(all(i)%rows)) all(i)%rows = all(i)%x
         if (any(ieee_is_finite(all(i)%rows))) rows = max(rows, maxval(all(i)%rows, mask=ieee_is_finite(all(i)%rows)))
      enddo
      if (all(first)%hist_at_set) then
         start = all(first)%hist_at
      elseif (started) then
         start = last + 2.0_R8P
      else
         start = 0.0_R8P
      endif
      if (allocated(up)) deallocate(up, down)
      ! a stack per row number: a series without some rows (missing values) still stacks on its own rows
      allocate(up(max(n, int(rows, I4P) + 1_I4P)), down(max(n, int(rows, I4P) + 1_I4P)))
      up = 0.0_R8P
      down = 0.0_R8P
      slot = 1.0_R8P / (real(k, R8P) + gap)
      j = 0_I4P
      do i = first, size(all, kind=I4P)
         if (all(i)%style%with /= WITH_HISTOGRAMS) cycle
         if (all(i)%hist_group /= g) cycle
         j = j + 1_I4P
         call lay(all(i), j)
      enddo
      if (mode == HIST_COLUMNSTACKED) then
         last = start + real(k - 1_I4P, R8P)
      else
         last = start + rows
      endif
      started = .true.
      ! the next group
      s = first + 1_I4P
      do while (s <= size(all, kind=I4P))
         if (all(s)%style%with == WITH_HISTOGRAMS) then
            if (all(s)%hist_group /= g) exit
         endif
         s = s + 1_I4P
      enddo
   enddo
   contains
      subroutine lay(series, j)
      !< The bars of `series`, the `j`-th of its group.
      type(series_object), intent(inout) :: series !< Histogram series.
      integer(I4P),        intent(in)    :: j      !< Rank in the group.
      integer(I4P)                       :: m      !< Rows of the series.
      integer(I4P)                       :: r      !< Row counter.

      m = size(series%values, kind=I4P)
      if (allocated(series%xlow)) deallocate(series%xlow)
      if (allocated(series%xhigh)) deallocate(series%xhigh)
      if (allocated(series%ylow)) deallocate(series%ylow)
      if (allocated(series%colors)) deallocate(series%colors)
      allocate(series%xlow(m), series%xhigh(m), series%ylow(m))
      select case (mode)
      case (HIST_ROWSTACKED)
         do r = 1_I4P, m
            series%x(r) = start + series%rows(r)
            series%xlow(r) = series%x(r) - 0.5_R8P * scale
            series%xhigh(r) = series%x(r) + 0.5_R8P * scale
            ! the stack of its row number (rows 0, 1, ...), as gnuplot
            if (ieee_is_finite(series%rows(r)) .and. series%rows(r) >= 0.0_R8P .and. &
                series%rows(r) < real(size(up), R8P)) then
               call stack(series, r, nint(series%rows(r), I4P) + 1_I4P)
            else
               call stack(series, r, r)
            endif
         enddo
      case (HIST_COLUMNSTACKED)
         ! one stack, each row in the color of its linetype
         allocate(series%colors(m))
         up = 0.0_R8P
         down = 0.0_R8P
         do r = 1_I4P, m
            series%x(r) = start + real(j - 1_I4P, R8P)
            series%xlow(r) = series%x(r) - 0.5_R8P * scale
            series%xhigh(r) = series%x(r) + 0.5_R8P * scale
            series%colors(r) = default_color(r, linecolors)
            ! `lc variable`: the row's own color
            if (allocated(series%own_colors)) then
               if (r <= size(series%own_colors, kind=I4P)) series%colors(r) = series%own_colors(r)
            endif
            call stack(series, r, 1_I4P)
         enddo
         ! the stack named under it by its title (gnuplot's columnstacked tic labels), unless labelled
         if (.not. allocated(series%xlabels) .and. len(series%title) > 0 .and. m > 0_I4P) then
            allocate(series%xlabels(m))
            series%xlabels = ''
            series%xlabels(1) = series%title
            series%label_axis = 'x'
         endif
      case default
         centre = (real(j, R8P) - 0.5_R8P * real(k + 1_I4P, R8P)) * slot
         do r = 1_I4P, m
            series%x(r) = start + series%rows(r)
            series%xlow(r) = series%x(r) + centre - 0.5_R8P * slot * scale
            series%xhigh(r) = series%x(r) + centre + 0.5_R8P * slot * scale
            series%ylow(r) = 0.0_R8P
            series%y(r) = series%values(r)
         enddo
      endselect
      ! rowstacked and clustered bars in their own colors (`lc variable`)
      if (mode /= HIST_COLUMNSTACKED .and. allocated(series%own_colors)) then
         if (size(series%own_colors) == m) series%colors = series%own_colors
      endif
      endsubroutine lay

      subroutine stack(series, r, p)
      !< Row `r` of `series` on the stack `p` (its positive or negative part).
      type(series_object), intent(inout) :: series !< Histogram series.
      integer(I4P),        intent(in)    :: r      !< Row.
      integer(I4P),        intent(in)    :: p      !< Stack.

      series%ylow(r) = 0.0_R8P
      series%y(r) = series%values(r)
      if (.not. ieee_is_finite(series%values(r))) return
      if (series%values(r) >= 0.0_R8P) then
         series%ylow(r) = up(p)
         up(p) = up(p) + series%values(r)
         series%y(r) = up(p)
      else
         series%ylow(r) = down(p)
         down(p) = down(p) + series%values(r)
         series%y(r) = down(p)
      endif
      endsubroutine stack
   endsubroutine layout_histograms


   subroutine render(self, backend, x0, y0, width, height, font_size, canvas, host)
   !< Render the panel into the pixel box of top-left corner (`x0`, `y0`) and size `width` x `height`, on a page of
   !< `canvas` width and height (the box when absent), where a user color box lies. `host` evaluates the link maps
   !< (`set link ... via`, `set nonlinear`) that call function blocks or assign variables: the script drawing it.
   class(axes_object),    intent(inout) :: self      !< Panel.
   class(backend_object), intent(inout) :: backend   !< Output device.
   real(R8P),             intent(in)    :: x0        !< Box left side [px].
   real(R8P),             intent(in)    :: y0        !< Box top side [px].
   real(R8P),             intent(in)    :: width     !< Box width [px].
   real(R8P),             intent(in)    :: height    !< Box height [px].
   real(R8P),             intent(in)    :: font_size !< Font size [px].
   real(R8P),             intent(in), optional :: canvas(2) !< Page width and height [px].
   class(expression_host), intent(inout), optional :: host !< Interpreter of the link maps (a script's), if any.
   real(R8P)                            :: area(4)   !< Plot area: left, right, top, bottom [px].
   real(R8P)                            :: box(4)    !< Box left to the rest of the panel by an outside key:
                                                     !< left, top, width, height [px].
   real(R8P)                            :: key(2)    !< Key width and height [px].
   real(R8P)                            :: above     !< Room for a key above the plot [px].
   type(axes_view)                      :: view      !< Panel geometry and ranges for the device.
   type(series_object), allocatable     :: raw(:)    !< Series of a polar panel as given (theta:r), restored after
                                                     !< the drawing of their projection.
   integer(I4P)                         :: s         !< Series counter.
   integer(I4P)                         :: grid(3)   !< Key entries, columns, rows.
   logical                              :: separate  !< Front objects in a layer of their own, over the overlays.
   type(map_geometry)                   :: geo       !< Geometry of a map view.
   logical                              :: map       !< A map view (gnuplot `splot` with `set view map`).
   real(R8P)                            :: spacing   !< The key spacing, a map view's restored after.
   real(R8P)                            :: map_s3(5) !< A map key's 3D entries (draw_key's sample3d) [px].
   real(R8P)                            :: karea(4)  !< Key area, and
   real(R8P)                            :: kbox(4)   !< key box (variables: no argument temporaries).
   real(R8P)                            :: tall      !< Height a vertical key wraps in [px].
   real(R8P)                            :: ch(5)     !< The device's character cell (char_cell) [px].

   self%canvas = [x0 + width, y0 + height]
   if (present(canvas)) self%canvas = canvas
   ! the ticks: gnuplot's terminal's v_tic (x axes) and h_tic (y axes) on a vector device, foresight's on a text one
   block
      real(R8P) :: c(5) !< Character cell [px].

      c = [0.0_R8P, 0.0_R8P, TICK_MAJOR, TICK_MAJOR, 0.0_R8P]
      if (.not. (backend%row_height() > 0.0_R8P .or. (self%three_d .and. self%view3d%map))) &
         c = backend%char_cell(font_size)
      self%xaxis%tics%length = c(3)
      self%x2axis%tics%length = c(3)
      self%yaxis%tics%length = c(4)
      self%y2axis%tics%length = c(4)
   endblock
   ! gnuplot's `clear` in a multiplot: the panel's box in the page color, over the panels drawn before
   if (self%cleared) call backend%rect(x0, y0, width, height, 'none', backend%theme%background, 0.0_R8P)
   if (.not. allocated(self%series)) allocate(self%series(0))
   if (size(self%series) > 0) then
      if (is_panel_chart(self%series(1)%style%with)) then
         ! a parallel axis plot on a vector device: gnuplot's 2D layout (boundary.c), its axes as x ticks
         if (self%series(1)%style%with == WITH_PARALLELAXES .and. .not. backend%row_height() > 0.0_R8P .and. &
             .not. (self%colorbox .and. self%series(1)%palette_mode == 1_I4P)) then
            call render_parallel(self, backend, x0, y0, width, height, font_size)
            return
         endif
         ! a panel chart alone: no axes, the chart and its key fill the panel below the title
         area = [x0 + PAD, x0 + width - PAD, y0 + PAD, y0 + height - PAD]
         if (self%has_title()) then
            backend%literal = self%title_plain
            backend%font = self%title_font
            call text_rows(backend, x0 + 0.5_R8P * width, y0 + PAD + element_px(backend, self%title_font, font_size), &
                           self%title, 'middle', row_step(backend, element_px(backend, self%title_font, font_size)), '')
            backend%literal = .false.
            backend%font = font_object()
            area(3) = area(3) + real(self%title_rows(), R8P) * LINE_HEIGHT * &
                      element_px(backend, self%title_font, font_size) + GAP
         endif
         select case (self%series(1)%style%with)
         case (WITH_PIE)
            call draw_pie(self, backend, area, font_size)
         case (WITH_GAUGE)
            call draw_gauges(self, backend, area, font_size)
         case (WITH_RADAR)
            call draw_radar(self, backend, area, font_size)
         case (WITH_PARALLELAXES)
            ! lc palette z: the color box of the z range at the right, as gnuplot
            if (self%colorbox .and. self%series(1)%palette_mode == 1_I4P .and. allocated(self%series(1)%zvalues)) then
               if (any(ieee_is_finite(self%series(1)%zvalues))) then
                  call self%cbaxis%setup(minval(self%series(1)%zvalues, mask=ieee_is_finite(self%series(1)%zvalues)), &
                                         maxval(self%series(1)%zvalues, mask=ieee_is_finite(self%series(1)%zvalues)), &
                                         .true., area(4) - area(3))
                  area(2) = area(2) - self%colorbox_width(backend, font_size)
                  call draw_parallel(self, backend, area, font_size)
                  call draw_colorbox(self, backend, area, [x0, y0, x0 + width, y0 + height], font_size)
                  return
               endif
            endif
            call draw_parallel(self, backend, area, font_size)
         case (WITH_SPIDERPLOT)
            call draw_spider(self, backend, area, font_size)
         case default
            call draw_rose(self, backend, area, font_size)
         endselect
         return
      endif
      if (all([(self%is_readout(s), s = 1_I4P, size(self%series, kind=I4P))])) then
         ! readouts alone: no axes, the block fills the panel below the title
         area = [x0 + PAD, x0 + width - PAD, y0 + PAD, y0 + height - PAD]
         if (self%has_title()) then
            backend%literal = self%title_plain
            backend%font = self%title_font
            call text_rows(backend, x0 + 0.5_R8P * width, y0 + PAD + element_px(backend, self%title_font, font_size), &
                           self%title, 'middle', row_step(backend, element_px(backend, self%title_font, font_size)), '')
            backend%literal = .false.
            backend%font = font_object()
            area(3) = area(3) + real(self%title_rows(), R8P) * LINE_HEIGHT * &
                      element_px(backend, self%title_font, font_size) + GAP
         endif
         if (self%readout) call draw_readouts(self, backend, area, font_size, .true.)
         return
      endif
   endif
   ! a 3D view: drawn apart (gnuplot's do_3dplot)
   if (self%three_d .and. .not. self%view3d%map) then
      call render_view3d(self, backend, x0, y0, width, height, font_size, host)
      return
   endif
   ! a map view's series as drawn (pm3d quadrangles, contour levels), before the key counts its entries: restored after
   map = self%three_d .and. self%view3d%map
   if (map) then
      raw = self%series
      call map_surfaces(self)
      ! gnuplot's 3D key rows are a character height apart (1.5 font sizes, not 1.25): restored after
      spacing = self%key_spacing
      self%key_spacing = spacing * 1.5_R8P / LINE_HEIGHT
   endif
   ! an outside key takes its side of the panel box; above the plot it goes below the title, as gnuplot
   box = [x0, y0, width, height]
   above = 0.0_R8P
   ! the height a vertical key wraps in: the plot's between its top and bottom margins, each the one set (gnuplot's
   ! plot bounds in do_key_layout: `set margins 0,0,0,0` the whole panel) or the automatic one
   ! (on a vector device the automatic top and bottom margins are gnuplot's, gnuplot_tb_margins: 20 rows of 18 px
   ! at 600x400 without tics, 12 at 300 px, as gnuplot; a text device keeps foresight's estimate of three rows)
   block
      real(R8P) :: tb(2)  !< Top and bottom margins [px].
      real(R8P) :: ytop   !< Plot top [px].
      real(R8P) :: ybot   !< Plot bottom [px].

      if (backend%row_height() > 0.0_R8P .or. map .or. trim(self%key_place()) == 'inside') then
         ! a text device, a map view (its key laid out by gnuplot's 3D rules, vector.dem's two columns), or a key inside
         ! the plot (gnuplot gives it less than the plot's height: cb_rgb_numbers' 3 columns of 12; the probes, 1.2,
         ! cover the keys in a margin)
         tb = [PAD + real(self%title_rows() + 1_I4P, R8P) * LINE_HEIGHT * font_size, PAD + 2.0_R8P * LINE_HEIGHT * font_size]
      else
         ! before the axes are set up: an x axis with its ticks on takes their row of labels and a line (one label
         ! row presumed), as gnuplot's boundary once they are
         block
            type(boundary_object) :: bk !< The boundary.

            bk = panel_boundary(self, backend, font_size)
            if (self%xaxis%tics%mode /= TICS_NONE .and. bk%xtic_textheight <= 0.0_R8P) bk%xtic_textheight = 2.0_R8P * bk%v
            tb = gnuplot_tb_margins(self, bk, font_size, height, 0.0_R8P)
         endblock
      endif
      ch = backend%char_cell(font_size)
      ytop = y0 + tb(1)
      ybot = y0 + height - tb(2)
      if (self%margin_user(3) >= 0.0_R8P) ytop = merge((1.0_R8P - self%margin_user(3)) * self%canvas(2), &
                                                       y0 + self%margin_user(3) * ch(1), self%margin_screen(3))
      if (self%margin_user(4) >= 0.0_R8P) ybot = merge((1.0_R8P - self%margin_user(4)) * self%canvas(2), &
                                                       y0 + height - self%margin_user(4) * ch(1), self%margin_screen(4))
      tall = ybot - ytop
   endblock
   call key_layout(self, backend, element_px(backend, self%key_font, font_size), width - 2.0_R8P * PAD, grid, key, &
                        tall=tall)
   if (self%key .and. grid(1) > 0_I4P) then
      if (key_gnuplot(self, backend)) then
         ! gnuplot's (do_key_layout): the margin takes the key's width or height; on the left a h_char before it
         block
            real(R8P) :: c(5) !< The key's character cell [px].

            c = backend%char_cell(element_px(backend, self%key_font, font_size))
            select case (self%key_place())
            case ('left')
               box(1) = x0 + c(2) + key(1)
               box(3) = width - c(2) - key(1)
            case ('right')
               box(3) = width - c(2) - key(1)
            case ('bottom')
               box(4) = height - key(2)
            case ('top')
               above = key(2)
            endselect
         endblock
      else
         select case (self%key_place())
         case ('left')
            box(1) = x0 + PAD + key(1)
            box(3) = width - PAD - key(1)
         case ('right')
            box(3) = width - PAD - key(1)
         case ('bottom')
            box(4) = height - PAD - key(2)
         case ('top')
            above = key(2) + GAP
         endselect
      endif
   endif
   if (self%polar) raw = self%series
   if (map) then
      ! gnuplot's map view: the area its 3D layout, independent of the tick labels (the ranges only, for `ratio -1`)
      area = [x0 + 6.0_R8P * font_size, x0 + width - 2.0_R8P * font_size, y0 + 2.0_R8P * font_size, &
              y0 + height - 4.0_R8P * font_size]
      call setup_axes(self, area, raw, host)
      geo = map_geometry_of(self, x0, y0, width, height, font_size)
      area = geo%area
      call setup_axes(self, area, raw, host)
      if (backend%enhanced) call plain_ticks(self)
   endif
   ! ticks depend on the plot area size, margins on the tick labels: refine a first guess twice
   if (.not. map) then
   associate(bx => box(1), by => box(2), bw => box(3), bh => box(4))
      area = [bx + 6.0_R8P * font_size, bx + bw - 2.0_R8P * font_size, &
              by + 2.0_R8P * font_size + above, by + bh - 4.0_R8P * font_size]
      call setup_axes(self, area, raw, host)
      if (backend%enhanced) call plain_ticks(self)
      self%x2_rise = x2labels_rise(self, backend, font_size)
      area = place_plot_area(self, backend, bx, by, bw, bh, font_size, above)
      call setup_axes(self, area, raw, host)
      if (backend%enhanced) call plain_ticks(self)
      self%x2_rise = x2labels_rise(self, backend, font_size)
      area = place_plot_area(self, backend, bx, by, bw, bh, font_size, above)
   endassociate
   endif
   ! the series colored by the palette, over the color axis just set up
   if (self%has_image(palette=.true.)) then
      if (allocated(self%colormaps)) then
         call paint_series(self%series, effective_palette(self%palette, backend%theme%name), self%cbaxis, self%colormaps)
      else
         call paint_series(self%series, effective_palette(self%palette, backend%theme%name), self%cbaxis)
      endif
   endif
   ! the labels in palette colors (`tc palette z|cb V|frac F`), over that color axis
   if (allocated(self%notes)) then
      if (any(self%notes%palette > 0_I4P)) call note_palette_colors(self%notes, self%notes%at%z, &
                                                                     effective_palette(self%palette, backend%theme%name), &
                                                                     self%cbaxis)
   endif

   view = axes_view(area=area, x=[self%xaxis%lo, self%xaxis%hi], y=[self%yaxis%lo, self%yaxis%hi], &
                    xlog=self%xaxis%log, ylog=self%yaxis%log, grid=self%grid, font_size=font_size)
   if (.not. (backend%row_height() > 0.0_R8P .or. map)) then
      block
         real(R8P) :: c(5) !< Character cell [px].

         c = backend%char_cell(font_size)
         view%cell = c(1:4)
      endblock
   endif
   view%xtics = self%xaxis%tics%attribute(self%xaxis%lo, self%xaxis%hi)
   if (self%xaxis%labelled()) view%xtics = labels_attribute(self%xaxis%labels)
   view%ytics = self%yaxis%tics%attribute(self%yaxis%lo, self%yaxis%hi)
   ! text labels from the data (`ytic`, `x2tic`, `y2tic` as `xtic`): the viewer keeps them through a zoom
   if (self%yaxis%labelled()) view%ytics = labels_attribute(self%yaxis%labels)
   view%xformat = ''
   view%yformat = ''
   if (self%xaxis%tics%has_format()) then
      view%xformat = self%xaxis%tics%format
   elseif (self%xaxis%tics%per_label) then
      ! the scripts' gnuplot labels, also when the viewer relabels
      view%xformat = '%h'
   endif
   if (self%yaxis%tics%has_format()) then
      view%yformat = self%yaxis%tics%format
   elseif (self%yaxis%tics%per_label) then
      ! the scripts' gnuplot labels, also when the viewer relabels
      view%yformat = '%h'
   endif
   view%mirror = [self%xaxis%tics%mirror, self%yaxis%tics%mirror, self%y2axis%tics%mirror]
   view%y2_active = self%y2_active
   if (self%y2_active) then
      view%y2 = [self%y2axis%lo, self%y2axis%hi]
      view%y2log = self%y2axis%log
      view%y2tics = self%y2axis%tics%attribute(self%y2axis%lo, self%y2axis%hi)
      if (self%y2axis%labelled()) view%y2tics = labels_attribute(self%y2axis%labels)
      view%y2format = ''
      if (self%y2axis%tics%has_format()) then
         view%y2format = self%y2axis%tics%format
      elseif (self%y2axis%tics%per_label) then
         ! the scripts' gnuplot labels, also when the viewer relabels
         view%y2format = '%h'
      endif
   endif
   view%x2_active = self%x2_active
   if (self%x2_active) then
      view%x2 = [self%x2axis%lo, self%x2axis%hi]
      view%x2log = self%x2axis%log
      view%x2mirror = self%x2axis%tics%mirror
      view%x2tics = self%x2axis%tics%attribute(self%x2axis%lo, self%x2axis%hi)
      if (self%x2axis%labelled()) view%x2tics = labels_attribute(self%x2axis%labels)
      view%x2format = ''
      if (self%x2axis%tics%has_format()) then
         view%x2format = self%x2axis%tics%format
      elseif (self%x2axis%tics%per_label) then
         ! the scripts' gnuplot labels, also when the viewer relabels
         view%x2format = '%h'
      endif
   endif
   ! tick labels with markup, drawn again by the viewer as enhanced text
   view%markup = axis_markup(self%xaxis) .or. axis_markup(self%yaxis)
   if (self%y2_active) view%markup = view%markup .or. axis_markup(self%y2axis)
   if (self%x2_active) view%markup = view%markup .or. axis_markup(self%x2axis)
   ! tick labels not read as enhanced text: `noenhanced` first
   view%xtics = place_words(self%xaxis, style_words(self%xaxis%tics, plain_word(self%xaxis%tics%plain, view%xtics)))
   view%ytics = place_words(self%yaxis, style_words(self%yaxis%tics, plain_word(self%yaxis%tics%plain, view%ytics)))
   if (self%y2_active) view%y2tics = place_words(self%y2axis, style_words(self%y2axis%tics, &
                                                                         plain_word(self%y2axis%tics%plain, view%y2tics)))
   if (self%x2_active) view%x2tics = place_words(self%x2axis, style_words(self%x2axis%tics, &
                                                                         plain_word(self%x2axis%tics%plain, view%x2tics)))
   view%gridlines = grid_words(self%grid_lines)
   view%gridstyle = ''
   if (allocated(self%grid_lc) .or. self%grid_lw /= 0.5_R8P .or. self%grid_dt > 0_I4P) then
      view%gridstyle = GRID_COLOR
      if (allocated(self%grid_lc)) view%gridstyle = self%grid_lc
      view%gridstyle = view%gridstyle//' '//real_str(self%grid_lw)//' '//self%grid_dash_array()
   endif
   view%xtime = time_attribute(self%xaxis)
   view%ytime = time_attribute(self%yaxis)
   view%y2time = time_attribute(self%y2axis)
   view%x2time = time_attribute(self%x2axis)
   call backend%begin_axes(view)
   ! annotations: objects behind the grid, then the back layer (labels, arrows, objects on the page)
   call annotate('behind', .false.)
   ! grid lines always emitted, hidden when off: an interactive viewer can toggle them (over the data with front)
   if (.not. self%grid_front) then
      call backend%begin_group('fs-grid', visible=self%grid)
      call draw_grid(self, backend, area)
      call backend%end_group
   endif
   call annotate('back', .false.)
   call backend%begin_plot_area(area(1), area(3), area(2) - area(1), area(4) - area(3))
   ! the objects in data space, clipped and zoomed with the data, behind it
   call annotate('behind', .true.)
   ! the polar grid and border are data geometry, zoomed with the series
   ! `set grid polar`, or `set grid` on a polar panel (rings at the r ticks, spokes at the theta ticks, as gnuplot)
   if (self%polar .and. (self%grid_polar > 0.0_R8P .or. self%grid)) then
      call backend%begin_group('fs-pgrid', visible=self%grid)
      call draw_polar_grid(self, backend)
      call backend%end_group
   endif
   ! the zero axes, data geometry behind the series (gnuplot `set zeroaxis`)
   if (any(self%zero_axes)) call draw_zero_axes(self, backend)
   ! the back objects over the grid and the zero axes, as gnuplot (windrose.dem: its centre disk)
   call annotate('back', .true.)
   do s = 1_I4P, size(self%series, kind=I4P)
      if (self%is_readout(s)) cycle
      call backend%begin_group('fs-series', series=s)
      if (self%series(s)%x2 .and. self%series(s)%y2) then
         call draw_series(self, backend, s, self%x2axis, self%y2axis, area, font_size)
      elseif (self%series(s)%x2) then
         call draw_series(self, backend, s, self%x2axis, self%yaxis, area, font_size)
      elseif (self%series(s)%y2) then
         call draw_series(self, backend, s, self%xaxis, self%y2axis, area, font_size)
      else
         call draw_series(self, backend, s, self%xaxis, self%yaxis, area, font_size)
      endif
      call backend%end_group
   enddo
   if (self%polar) then
      associate(radius => polar_rho(self%raxis, self%raxis%hi))
         if (self%border_polar) call backend%data_polyline(circle_u(radius), circle_v(radius), FRAME_COLOR, 1.0_R8P, '')
         ! the r axis towards the right of the page, as gnuplot
         if (self%raxis_on) call backend%data_polyline(self%xaxis%to_unit([0.0_R8P, radius]), &
                                                       self%yaxis%to_unit([0.0_R8P, 0.0_R8P]), FRAME_COLOR, 1.0_R8P, '')
      endassociate
   endif
   ! gnuplot's front objects cover the points: on a device with overlays, in a layer of their own over them
   separate = .false.
   if (allocated(self%objects)) then
      if (has_shapes(self%objects, 'front', .true.)) then
         call backend%end_plot_area
         call backend%front_area(.true., separate)
         call annotate('front', .true.)
         call backend%front_area(.false., separate)
         if (.not. separate) call backend%end_plot_area
      endif
   endif
   if (.not. separate) then
      call annotate('front', .true.)
      call backend%end_plot_area
   endif
   if (self%grid_front) then
      call backend%begin_group('fs-grid', visible=self%grid)
      call draw_grid(self, backend, area)
      call backend%end_group
   endif
   if (map) then
      call draw_map_frame(self, backend, geo, font_size)
   else
      call draw_frame(self, backend, area, box(1), box(2), box(1) + box(3), font_size)
   endif
   if (self%stamp) call draw_stamp(self, backend, x0, y0, height, font_size)
   call annotate('front', .false.)
   if (self%polar) then
      call backend%begin_group('fs-polar')
      call draw_polar_axes(self, backend, area, font_size)
      call backend%end_group
   endif
   if (self%key .and. grid(1) > 0_I4P) then
      ! a map's key is gnuplot's 3D one (graph3d): its samples about anchors set by the texts
      if (map) map_s3 = map_key_entries(self, geo, element_px(backend, self%key_font, font_size))
      if (map .and. .not. (self%key_at .or. self%key_outside)) then
         ! gnuplot's 3D key inside the map (do_3dkey_layout): its title ends 2 tick lengths and 6 characters left of the
         ! border, its first row a tick length and half a character below the top
         block
            real(R8P) :: dx !< Shift left [px].
            real(R8P) :: dy !< Shift down [px].

            dx = 2.0_R8P * geo%vtic + 6.0_R8P * geo%hchar - 52.0_R8P / 12.0_R8P * font_size
            dy = geo%vtic + 0.5_R8P * geo%vchar + geo%shift - 19.2_R8P / 12.0_R8P * font_size
            karea = [area(1) + dx, area(2) - dx, area(3) + dy, area(4) - dy]
            kbox = [x0, y0, x0 + width, y0 + height]
            call draw_key(self, backend, karea, kbox, element_px(backend, self%key_font, font_size), grid, key, &
                               sample3d=map_s3)
         endblock
      elseif (map) then
         kbox = [x0, y0, x0 + width, y0 + height]
         call draw_key(self, backend, area, kbox, element_px(backend, self%key_font, font_size), grid, key, &
                            sample3d=map_s3)
      else
         kbox = [x0, y0, x0 + width, y0 + height]
         call draw_key(self, backend, area, kbox, element_px(backend, self%key_font, font_size), grid, key)
      endif
   endif
   call draw_titles_at(self, backend, area, font_size)
   if (self%colorbox .and. self%has_image(palette=.true.)) then
      if (map) then
         call draw_colorbox(self, backend, area, [x0, y0, x0 + width, y0 + height], font_size, geo)
      else
         call draw_colorbox(self, backend, area, [x0, y0, x0 + width, y0 + height], font_size)
      endif
   endif
   if (self%readout .and. any([(self%is_readout(s), s = 1_I4P, size(self%series, kind=I4P))])) &
      call draw_readouts(self, backend, area, font_size, .false.)
   call backend%end_axes
   if (self%polar .or. map) call move_alloc(raw, self%series)
   if (map) self%key_spacing = spacing
   contains
      subroutine annotate(layer, data_space)
      !< The annotations of `layer`: the objects in data space (`data_space`), or the page ones with the labels and
      !< arrows of the layer (`front`, else the back one).
      character(len=*), intent(in) :: layer      !< `behind`, `back` or `front`.
      logical,          intent(in) :: data_space !< The data space objects, else the page annotations.

      ! a map's grid walls (`set wall`) behind its back objects, gnuplot's (the vertical ones seen edge-on)
      if (map .and. layer == 'back' .and. any(self%wall_on)) call map_walls(data_space)
      ! the pixmaps on the page before the objects of their layer, as gnuplot
      if (.not. data_space .and. allocated(self%pixmaps)) &
         call draw_pixmaps(self%pixmaps, layer, backend, area, self%canvas, font_size, self%xaxis, self%yaxis, &
                           self%x2axis, self%y2axis)
      if (allocated(self%objects)) call draw_shapes(self%objects, layer, data_space, backend, area, self%canvas, &
                                                    font_size, self%xaxis, self%yaxis, self%x2axis, self%y2axis, table=self%dashes)
      if (data_space .or. layer == 'behind') return
      if (allocated(self%notes)) call draw_notes(self%notes, layer == 'front', backend, area, self%canvas, font_size, &
                                                  self%xaxis, self%yaxis, self%x2axis, self%y2axis)
      if (allocated(self%arrows)) call draw_note_arrows(self%arrows, layer == 'front', backend, area, self%canvas, &
                                                   font_size, self%xaxis, self%yaxis, self%x2axis, self%y2axis)
      endsubroutine annotate

      subroutine map_walls(data_space)
      !< The grid walls drawn of a map view, in the back layer (the data space ones, else the page ones).
      logical, intent(in)             :: data_space !< The data space walls, else the page ones.
      type(shape_object), allocatable :: walls(:)   !< The walls drawn.
      integer(I4P)                    :: k, j       !< Counters.

      allocate(walls(count(self%wall_on)))
      j = 0_I4P
      do k = 1_I4P, 5_I4P
         if (.not. self%wall_on(k)) cycle
         j = j + 1_I4P
         walls(j) = self%walls(k)
         walls(j)%layer = 'back'
      enddo
      call draw_shapes(walls, 'back', data_space, backend, area, self%canvas, font_size, self%xaxis, self%yaxis, &
                       self%x2axis, self%y2axis, table=self%dashes)
      endsubroutine map_walls
      pure function circle_u(rho) result(u)
      !< Unit abscissae of the circle of radius `rho` [r units] about the pole.
      real(R8P), intent(in)  :: rho  !< Radius.
      real(R8P), allocatable :: u(:) !< Unit abscissae.
      real(R8P), allocatable :: c(:) !< Abscissae [r units] (allocatable: nvfortran 26.9 does not allocate
                                     !< `u` for an elemental reference of constant extent, as the constructor's).
      integer(I4P)           :: k    !< Vertex counter.

      c = [(rho * cos(2.0_R8P * PI_R8 * real(k, R8P) / real(CIRCLE_SIDES, R8P)), k = 0_I4P, CIRCLE_SIDES)]
      u = self%xaxis%to_unit(c)
      endfunction circle_u

      pure function circle_v(rho) result(v)
      !< Unit ordinates of the circle of radius `rho` [r units] about the pole.
      real(R8P), intent(in)  :: rho  !< Radius.
      real(R8P), allocatable :: v(:) !< Unit ordinates.
      real(R8P), allocatable :: c(:) !< Ordinates [r units] (allocatable: nvfortran 26.9 does not allocate
                                     !< `v` for an elemental reference of constant extent, as the constructor's).
      integer(I4P)           :: k    !< Vertex counter.

      c = [(rho * sin(2.0_R8P * PI_R8 * real(k, R8P) / real(CIRCLE_SIDES, R8P)), k = 0_I4P, CIRCLE_SIDES)]
      v = self%yaxis%to_unit(c)
      endfunction circle_v
   endsubroutine render

   ! private procedures

   subroutine render_view3d(self, backend, x0, y0, width, height, font_size, host)
   !< Render a 3D view of the panel into the pixel box of top-left corner (`x0`, `y0`) and size `width` x `height`, as
   !< gnuplot 6.0's do_3dplot draws it (foresight_view3d's view3d_setup): the x, y and z ranges of the series, the back
   !< of the box (its back edges and verticals, the ticks and their labels), the series projected on the page and drawn
   !< as 2D series of page coordinates, the front of the box (its front edges, the axis labels), the key at the top right
   !< of the plot bounds and the title above them.
   class(axes_object),    intent(inout) :: self      !< Panel.
   class(backend_object), intent(inout) :: backend   !< Output device.
   real(R8P),             intent(in)    :: x0        !< Box left side [px].
   real(R8P),             intent(in)    :: y0        !< Box top side [px].
   real(R8P),             intent(in)    :: width     !< Box width [px].
   real(R8P),             intent(in)    :: height    !< Box height [px].
   real(R8P),             intent(in)    :: font_size !< Font size [px].
   class(expression_host), intent(inout), optional :: host !< Interpreter of the link maps (a script's), if any.
   type(series_object), allocatable     :: raw(:)    !< Series as given, restored after.
   type(label_object), allocatable      :: notes(:)  !< Labels as given, restored after.
   real(R8P), allocatable               :: qx(:,:)   !< Hidden surface quadrangles, page abscissae (4, quadrangle).
   real(R8P), allocatable               :: qy(:,:)   !< Their page ordinates.
   real(R8P), allocatable               :: qdepth(:) !< Their depths (view z, the nearest largest).
   character(len=24), allocatable       :: qcolor(:) !< Their line colors.
   real(R8P), allocatable               :: qlw(:)    !< Their line widths [px].
   integer(I4P), allocatable            :: order(:)  !< Painting order of the quadrangles.
   type(arrow_object), allocatable      :: arrows(:) !< Arrows as given, restored after.
   type(shape_object), allocatable      :: shapes(:) !< Objects as given, restored after.
   type(shape_object), allocatable      :: walls(:)  !< The grid walls drawn, on the page.
   integer(I4P)                         :: jw        !< Walls drawn.
   type(view3d_frame)                   :: f         !< The view.
   type(axes_view)                      :: view      !< Panel geometry for the device.
   real(R8P)                            :: area(4)   !< A plot area guess, then the panel box [px].
   real(R8P)                            :: bounds(4) !< gnuplot's plot bounds: left, right, top, bottom [px].
   real(R8P)                            :: box(4)    !< gnuplot's panel box: left, top, width, height [px].
   real(R8P)                            :: key(2)    !< Key width and height [px].
   real(R8P)                            :: zr(2)     !< z extent of the series.
   real(R8P)                            :: spacing   !< The key spacing, restored after.
   real(R8P)                            :: kbox(4)   !< Key box, and
   real(R8P)                            :: korigin(2) !< key origin (variables: no argument temporaries).
   real(R8P)                            :: xr3(2), yr3(2), zr3(2) !< Axis ends of the view, and
   logical                              :: logs3(3)  !< its log axes (variables: no argument temporaries).
   type(palette_object)                 :: pal3      !< Effective palette.
   type(series_object), allocatable     :: hraw(:)   !< Series before their projection (hidden3d).
   type(map_geometry)                   :: g3        !< The view's character and tick sizes, for the color box [px].
   real(R8P)                            :: cbox3(4)  !< Default color box: left, top, width, height [px].
   real(R8P)                            :: dx        !< gnuplot's xinkey [units].
   real(R8P)                            :: dy        !< gnuplot's yinkey [units].
   real(R8P)                            :: km(6)     !< gnuplot's key metrics (key3d_metrics) [units].
   real(R8P)                            :: s3(5)     !< gnuplot's 3D key entries (draw_key's sample3d) [px].
   real(R8P)                            :: side      !< Width of a key outside, right (negative: left) [units].
   real(R8P)                            :: below     !< Height of a key below [units].
   integer(I4P)                         :: grid(3)   !< Key entries, columns, rows.
   integer(I4P)                         :: lines     !< Title lines.
   integer(I4P)                         :: s         !< Series counter.
   integer(I4P)                         :: k         !< Character counter.
   logical                              :: zfound    !< Any z value.

   raw = self%series
   ! the contour lines of the surfaces (`set contour`), each surface's levels after it, as gnuplot's graph3d
   if (self%contour%on) call view3d_contours(self)
   ! the pm3d surfaces, pending until the view is known (their color range first)
   call view3d_pm3d_marks(self)
   ! the ranges of the 3D points alone (not the baselines of the 2D styles: impulses, boxes)
   do s = 1_I4P, size(self%series, kind=I4P)
      if (.not. allocated(self%series(s)%z)) cycle
      if (allocated(self%series(s)%ylow)) deallocate(self%series(s)%ylow)
      if (allocated(self%series(s)%yhigh)) deallocate(self%series(s)%yhigh)
   enddo
   area = [x0 + 6.0_R8P * font_size, x0 + width - 2.0_R8P * font_size, y0 + 2.0_R8P * font_size, &
           y0 + height - 4.0_R8P * font_size]
   call setup_axes(self, area, raw, host)
   call view3d_zextent(self%series, self%zaxis%log, self%xaxis, self%yaxis, zr, zfound)
   ! `set zrange [..] noextend`: the autoscaled ends at the data
   self%zaxis%tight = self%zaxis%noextend
   call self%zaxis%setup(zr(1), zr(2), zfound, area(4) - area(3))
   ! labels in palette colors without a palette series: the color axis autoscaled over the heights of the data (not
   ! the z range), as gnuplot's
   ! (no color box drawn: not extended to its ticks)
   if (notes_in_palette(self) .and. .not. self%has_image(palette=.true.)) then
      self%cbaxis%tight = .true.
      call self%cbaxis%setup(zr(1), zr(2), zfound, area(4) - area(3))
   endif
   if (backend%enhanced) call plain_ticks(self)
   lines = 0_I4P
   if (self%has_title()) lines = 1_I4P + count([(self%title(k:k) == '\', k = 1_I4P, len(self%title, kind=I4P))])
   ! the key's entries (gnuplot's 3D key rows are a character height apart: 1.5 font sizes, not 1.25, restored after)
   ! and gnuplot's room for a key outside (boundary3d): below the plot, at its right or left
   spacing = self%key_spacing
   self%key_spacing = spacing * 1.5_R8P / LINE_HEIGHT
   ! the height a vertical key wraps in: gnuplot's 3D plot bounds before the key (boundary3d: the title's rows and 1.5
   ! v_char off the top, 2.5 v_char off the bottom), less a v_char and the key title's row (probed: 6 entries in 300 px
   ! wide pages 130 to 220 high wrap at floor(room / v_char) rows, the columns then balanced)
   block
      real(R8P) :: vc(5) !< The device's character cell [px].
      real(R8P) :: room  !< The key's height [px].

      vc = backend%char_cell(font_size)
      room = height - vc(1) * (real(lines, R8P) + 1.5_R8P) - 1.0_R8P - (2.5_R8P * vc(1) + 1.0_R8P) - vc(1)
      if (allocated(self%key_title)) then
         if (len(self%key_title) > 0) room = room - vc(1)
      endif
      call key_layout(self, backend, element_px(backend, self%key_font, font_size), width - 2.0_R8P * PAD, grid, key, &
                           tall=room)
   endblock
   call key3d_metrics(self, font_size, grid, km)
   side = 0.0_R8P
   below = 0.0_R8P
   if (self%key .and. grid(1) > 0_I4P .and. .not. self%key_at) then
      select case (self%key_place())
      case ('bottom')
         below = real(grid(3), R8P) * km(2) + km(5)
      case ('right')
         side = km(4) * real(grid(2), R8P) - 2.0_R8P * km(1)
      case ('left')
         side = -(km(4) * real(grid(2), R8P) - 2.0_R8P * km(1))
      endselect
   endif
   ! gnuplot's panel box (a multiplot layout's: its title band one character high), else the rendering one
   box = [x0, y0, width, height]
   if (self%box3d(1) >= 0.0_R8P) box = [self%box3d(1) * self%canvas(1), &
                                        (1.0_R8P - self%box3d(2) - self%box3d(4)) * self%canvas(2), &
                                        self%box3d(3) * self%canvas(1), self%box3d(4) * self%canvas(2)]
   xr3 = [self%xaxis%lo, self%xaxis%hi]
   yr3 = [self%yaxis%lo, self%yaxis%hi]
   zr3 = [self%zaxis%lo, self%zaxis%hi]
   logs3 = [self%xaxis%log, self%yaxis%log, self%zaxis%log]
   pal3 = effective_palette(self%palette, backend%theme%name)
   f = view3d_setup(self%view3d, box, self%canvas, font_size, lines, xr3, yr3, zr3, logs3, &
                    self%xaxis%tics%mode /= TICS_NONE .or. self%yaxis%tics%mode /= TICS_NONE .or. &
                    iand(self%border, 15_I4P) /= 0_I4P, self%margin_user, self%margin_screen, side, below)
   ! the scene of the view, for an HTML page's mouse rotation (the pm3d quadrangles added as they are colored)
   self%scene_on = backend%wants_scene() .and. .not. self%view3d%map .and. self%view3d%projection == 0_I4P
   self%scene3d = scene3d_object()
   if (self%scene_on) call view3d_scene(self, f)
   ! the pm3d quadrangles of the pending surfaces, projected (gnuplot's pm3d_plot)
   if (any(self%series%pm3d_pending) .or. (self%pm3d%direction == 3_I4P .and. has_depth_objects(self))) &
      call view3d_pm3d_quads(self, f, pal3)
   ! the contours on the base plane (gnuplot's cntr3d_lines: x, y at base_z)
   do s = 1_I4P, size(self%series, kind=I4P)
      if (.not. self%series(s)%contour_base) cycle
      if (.not. allocated(self%series(s)%z)) cycle
      where (ieee_is_finite(self%series(s)%z)) self%series(s)%z = merge(10.0_R8P**f%base_z, f%base_z, f%log(3))
   enddo
   ! the series as they are before their projection (one to one with those projected: pm3d and contours inserted)
   hraw = self%series
   call view3d_project(self%series, f, self%view3d%surface, self%view3d%hidden3d)
   ! set hidden3d: the grid surfaces as opaque quadrangles, painted back to front (their own lines not drawn)
   if (self%view3d%hidden3d .and. self%view3d%surface) call hidden_quads(hraw, f, self%series, qx, qy, qdepth, qcolor, &
                                                                         qlw)
   ! the annotations at their projected positions (screen fractions), restored after
   if (allocated(self%notes)) then
      notes = self%notes
      do k = 1_I4P, size(self%notes, kind=I4P)
         self%notes(k)%at = view3d_place(f, self%notes(k)%at, self%canvas, self%xaxis, self%yaxis, &
                                         self%zaxis)
         call view3d_label_offset(f, self%notes(k), self%canvas, self%xaxis, self%yaxis, self%zaxis)
      enddo
   endif
   if (allocated(self%arrows)) then
      arrows = self%arrows
      do k = 1_I4P, size(self%arrows, kind=I4P)
         if (self%arrows(k)%relative) then
            ! rto: the tip the tail moved by the relative vector, in each coordinate's system
            self%arrows(k)%to%x = self%arrows(k)%from%x + self%arrows(k)%to%x
            self%arrows(k)%to%y = self%arrows(k)%from%y + self%arrows(k)%to%y
            self%arrows(k)%to%z = self%arrows(k)%from%z + self%arrows(k)%to%z
            self%arrows(k)%to%sx = self%arrows(k)%from%sx
            self%arrows(k)%to%sy = self%arrows(k)%from%sy
            self%arrows(k)%to%sz = self%arrows(k)%from%sz
            self%arrows(k)%relative = .false.
         endif
         self%arrows(k)%from = view3d_place(f, self%arrows(k)%from, self%canvas, self%xaxis, self%yaxis, &
                                            self%zaxis)
         if (.not. self%arrows(k)%polar) &
            self%arrows(k)%to = view3d_place(f, self%arrows(k)%to, self%canvas, self%xaxis, self%yaxis, &
                                             self%zaxis)
      enddo
   endif
   if (allocated(self%objects)) then
      shapes = self%objects
      do k = 1_I4P, size(self%objects, kind=I4P)
         call view3d_shape(f, self%objects(k), self%canvas, self%xaxis, self%yaxis, self%zaxis, &
                           self%view3d%scale)
      enddo
   endif
   ! the grid walls on the page (`set wall`)
   allocate(walls(count(self%wall_on)))
   jw = 0_I4P
   do k = 1_I4P, 5_I4P
      if (.not. self%wall_on(k)) cycle
      jw = jw + 1_I4P
      walls(jw) = self%walls(k)
      call view3d_shape(f, walls(jw), self%canvas, self%xaxis, self%yaxis, self%zaxis, self%view3d%scale)
   enddo
   ! the series colored by the palette, over the color axis set up with the ranges
   if (self%has_image(palette=.true.)) then
      if (allocated(self%colormaps)) then
         call paint_series(self%series, effective_palette(self%palette, backend%theme%name), self%cbaxis, self%colormaps)
      else
         call paint_series(self%series, effective_palette(self%palette, backend%theme%name), self%cbaxis)
      endif
   endif
   ! the labels in palette colors, of their z as given (not projected)
   if (allocated(self%notes) .and. allocated(notes)) then
      if (size(notes) == size(self%notes)) then
         if (any(self%notes%palette > 0_I4P)) call note_palette_colors(self%notes, notes%at%z, &
                                                                        effective_palette(self%palette, &
                                                                                          backend%theme%name), &
                                                                        self%cbaxis)
      endif
   endif
   ! the projected series are page coordinates: the page axes map them one to one
   area = [x0, x0 + width, y0, y0 + height]
   self%page_x%lo = area(1)
   self%page_x%hi = area(2)
   self%page_x%log = .false.
   self%page_y%lo = -area(4)
   self%page_y%hi = -area(3)
   self%page_y%log = .false.
   view = axes_view(area=area, x=[area(1), area(2)], y=[-area(4), -area(3)], font_size=font_size)
   view%three_d = .true.
   call backend%begin_axes(view)
   if (self%scene_on) then
      block
         character(len=:), allocatable :: keep !< The title, kept while turning.

         keep = ''
         if (self%has_title()) keep = self%title
         call backend%scene(self%scene3d%json(f, self%view3d%rot_x, self%view3d%rot_z, &
                                              real(real(self%view3d%scale, R4P), R8P), self%view3d%azimuth, keep))
      endblock
      self%scene3d = scene3d_object()
      self%scene_on = .false.
   endif
   ! gnuplot's order: the objects behind, the back of the box, the back objects, labels and arrows, the series, the
   ! front of the box, the front objects, labels and arrows
   call annotate3d('behind')
   call draw_view3d_frame(self, backend, f, .false., font_size, raw)
   call annotate3d('back')
   if (allocated(qdepth)) then
      if (size(qdepth) > 0) then
         order = sorted(qdepth)
         call backend%begin_group('fs-hidden3d')
         do k = 1_I4P, size(order, kind=I4P)
            call backend%polygon(qx(:, order(k)), qy(:, order(k)), 'white', 1.0_R8P, trim(qcolor(order(k))), &
                                 qlw(order(k)))
         enddo
         call backend%end_group
      endif
   endif
   call backend%begin_plot_area(area(1), area(3), area(2) - area(1), area(4) - area(3))
   do s = 1_I4P, size(self%series, kind=I4P)
      if (self%is_readout(s)) cycle
      ! hidden3d: circles and vectors drawn below, far to near
      if (self%view3d%hidden3d .and. allocated(self%series(s)%depth)) cycle
      call backend%begin_group('fs-series', series=s)
      call draw_series(self, backend, s, self%page_x, self%page_y, area, font_size)
      call backend%end_group
   enddo
   if (self%view3d%hidden3d) call paint_depths
   call backend%end_plot_area
   call draw_view3d_frame(self, backend, f, .true., font_size, raw)
   call draw_titles_at3d(self, backend, f, raw, font_size)
   call annotate3d('front')
   ! the plot bounds (gnuplot's page_bounds, the key's) [px]
   bounds = [f%bounds(1) * 0.01_R8P, f%bounds(2) * 0.01_R8P, f%height - f%bounds(4) * 0.01_R8P, &
             f%height - f%bounds(3) * 0.01_R8P]
   if (self%key .and. grid(1) > 0_I4P) then
      ! gnuplot's entries about their anchors: key character, sample, (first anchor), column width, text extent
      s3 = [km(1), km(3), -huge(1.0_R8P), km(4), km(1) * real(nint((km(4) - km(3)) / km(1)) - 3_I4P, R8P)] * &
           [0.01_R8P, 0.01_R8P, 1.0_R8P, 0.01_R8P, 0.01_R8P]
      if (self%key_at .and. .not. all(self%key_system == 'screen')) then
         kbox = [x0, y0, x0 + width, y0 + height]
         call draw_key(self, backend, bounds, kbox, element_px(backend, self%key_font, font_size), grid, key, &
                            sample3d=s3)
      else
         ! gnuplot's do_3dkey_layout: the first entry's text ends a character left of its sample (xinkey), its row
         ! centred half an entry below the top of the entries (yinkey), placed in the plot bounds; foresight's key box
         ! drawn so that its first entry lands there
         call key3d_origin(self, f, km, grid, dx, dy)
         ! the first entry's anchor (gnuplot's xinkey): with reverse its key_size_left a character and the sample; below
         ! the plot the columns share its width (key_col_wth)
         if (self%key_place() == 'bottom' .and. grid(2) > 1_I4P) &
            s3(4) = aint((f%bounds(2) - f%bounds(1)) / real(grid(2), R8P)) * 0.01_R8P
         s3(3) = dx * 0.01_R8P
         if (self%key_reverse) s3(3) = (dx + km(1) + km(3) - km(1) * real(nint((km(4) - km(3)) / km(1)) - 2_I4P, R8P)) &
                                       * 0.01_R8P
         ! below the plot, gnuplot's columns share its width (key_col_wth): foresight's entries as wide
         if (self%key_place() == 'bottom' .and. grid(2) > 1_I4P) &
            key(1) = real(grid(2), R8P) * (f%bounds(2) - f%bounds(1)) / real(grid(2), R8P) * 0.01_R8P - GAP
         kbox = [x0, y0, x0 + width, y0 + height]
         korigin = [(dx - km(1)) * 0.01_R8P - (key(1) + GAP) / real(grid(2), R8P) + GAP + &
                    52.0_R8P / 12.0_R8P * font_size - PAD, &
                    f%height - (dy - 0.5_R8P * km(2)) * 0.01_R8P + f%shift - 19.2_R8P / 12.0_R8P * font_size + GAP]
         ! a key title: dy is already below its row (gnuplot's key_title_height), draw_key's own title row above
         ! the entries is taken back (probed: the title on the first entry's row without one, the entries a v_char below)
         if (allocated(self%key_title)) then
            if (len(self%key_title) > 0) korigin(2) = korigin(2) - LINE_HEIGHT * &
                                                       element_px(backend, self%key_title_font, font_size)
         endif
         call draw_key(self, backend, bounds, kbox, element_px(backend, self%key_font, font_size), grid, key, &
                            origin=korigin, sample3d=s3)
      endif
   endif
   if (self%has_title()) then
      backend%literal = self%title_plain
      backend%boxed = self%title_boxed
      backend%font = self%title_font
      block
         real(R8P) :: d(2)    !< Title shift [px, y down].
         real(R8P) :: o(2)    !< The box origin on the page [px].
         real(R8P) :: g(2)    !< The graph offset's end on the page [px].

         d = offset_px(self%title_offset, self%title_offset_system, [0.0_R8P, 0.0_R8P], self%canvas, font_size)
         ! graph offsets through the view, gnuplot's map3d_position_r: from the box origin (x, y, z at their minima)
         if (all(self%title_offset_system == 'graph')) then
            o = view3d_page(f, view3d_xyz(f, f%x(1), f%y(1), f%z(1), linear=.true.))
            g = view3d_page(f, view3d_xyz(f, f%x(1) + self%title_offset(1) * (f%x(2) - f%x(1)), &
                                          f%y(1) + self%title_offset(2) * (f%y(2) - f%y(1)), f%z(1), linear=.true.))
            d = g - o
         endif
         call text_rows(backend, f%title(1) * 0.01_R8P + d(1), f%height - f%title(2) * 0.01_R8P + f%shift + d(2), &
                        self%title, trim(self%title_anchor), f%vchar * 0.01_R8P, trim(self%title_color))
      endblock
      backend%literal = .false.
      backend%boxed = .false.
      backend%font = font_object()
   endif
   ! the color box, gnuplot's default for a 3D plot: from 0.709 to 0.778 of the x scale right of the middle, from 0.147
   ! below to 0.497 above it of the y scale (draw_color_smooth_box), its ticks both sides inward
   if (self%colorbox .and. self%has_image(palette=.true.)) then
      g3%hchar = f%hchar * 0.01_R8P
      g3%vchar = f%vchar * 0.01_R8P
      g3%vtic = f%vtic * 0.01_R8P
      g3%shift = f%shift
      cbox3 = [(f%xmiddle + 0.709_R8P * f%xscaler) * 0.01_R8P, f%height - (f%ymiddle + 0.497_R8P * f%yscaler) * 0.01_R8P, &
               0.069_R8P * f%xscaler * 0.01_R8P, 0.644_R8P * f%yscaler * 0.01_R8P]
      kbox = [x0, y0, x0 + width, y0 + height]
      call draw_colorbox(self, backend, area, kbox, font_size, g3, cbox3)
   endif
   call backend%end_axes
   self%key_spacing = spacing
   self%series = raw
   if (allocated(notes)) self%notes = notes
   if (allocated(arrows)) self%arrows = arrows
   if (allocated(shapes)) self%objects = shapes
   contains
      subroutine annotate3d(layer)
      !< The annotations of `layer` (`behind`, `back`, `front`), their positions on the page already.
      character(len=*), intent(in) :: layer !< Layer.

      ! gnuplot's order: the back walls before the back pixmaps and objects, the front ones after the front objects
      if (layer == 'back' .and. size(walls) > 0) call draw_shapes(walls, layer, .false., backend, area, self%canvas, &
                                                                  font_size, self%xaxis, self%yaxis, self%x2axis, &
                                                                  self%y2axis, table=self%dashes)
      if (allocated(self%pixmaps)) call draw_pixmaps(self%pixmaps, layer, backend, area, self%canvas, font_size, &
                                                     self%xaxis, self%yaxis, self%x2axis, self%y2axis)
      if (allocated(self%objects)) call draw_shapes(self%objects, layer, .false., backend, area, self%canvas, font_size, &
                                                    self%xaxis, self%yaxis, self%x2axis, self%y2axis, table=self%dashes)
      if (layer == 'front' .and. size(walls) > 0) call draw_shapes(walls, layer, .false., backend, area, self%canvas, &
                                                                   font_size, self%xaxis, self%yaxis, self%x2axis, &
                                                                   self%y2axis, table=self%dashes)
      if (layer == 'behind') return
      if (allocated(self%notes)) call draw_notes(self%notes, layer == 'front', backend, area, self%canvas, font_size, &
                                                 self%xaxis, self%yaxis, self%x2axis, self%y2axis)
      if (allocated(self%arrows)) call draw_note_arrows(self%arrows, layer == 'front', backend, area, self%canvas, &
                                                        font_size, self%xaxis, self%yaxis, self%x2axis, self%y2axis)
      endsubroutine annotate3d

      subroutine paint_depths
      !< The circles and vectors of every series in one far-to-near order of their depths (gnuplot's hidden3d sorts its
      !< edges by zmin, a circle a zero-length edge; equal depths in the order of the series), each in its series' group.
      real(R8P),    allocatable :: keys(:)  !< Depths.
      integer(I4P), allocatable :: owner(:,:) !< Series and point of each.
      integer(I4P), allocatable :: by(:)    !< Far-to-near order.
      integer(I4P)              :: m        !< Elements.
      integer(I4P)              :: j        !< Point counter.
      integer(I4P)              :: e        !< Element counter.
      integer(I4P)              :: k        !< Series counter (not the host's).

      m = 0_I4P
      do k = 1_I4P, size(self%series, kind=I4P)
         if (allocated(self%series(k)%depth)) m = m + size(self%series(k)%depth, kind=I4P)
      enddo
      if (m == 0_I4P) return
      allocate(keys(m), owner(2, m))
      m = 0_I4P
      do k = 1_I4P, size(self%series, kind=I4P)
         if (self%is_readout(k) .or. .not. allocated(self%series(k)%depth)) cycle
         do j = 1_I4P, size(self%series(k)%depth, kind=I4P)
            if (.not. (ieee_is_finite(self%series(k)%x(j)) .and. ieee_is_finite(self%series(k)%y(j)))) cycle
            m = m + 1_I4P
            ! equal depths (a bond's end at its atom, equal but for rounding) keep the order of the series and points
            ! (gnuplot's sort keeps the order the edges were stored in): the depths rounded to 1e-9, the sort stable
            keys(m) = anint(self%series(k)%depth(j) * 1.0e9_R8P)
            owner(:, m) = [k, j]
         enddo
      enddo
      if (m == 0_I4P) return
      by = sorted(keys(1:m))
      do e = 1_I4P, m
         call backend%begin_group('fs-series', series=owner(1, by(e)))
         call draw_series(self, backend, owner(1, by(e)), self%page_x, self%page_y, area, font_size, only=owner(2, by(e)))
         call backend%end_group
      enddo
      endsubroutine paint_depths
   endsubroutine render_view3d


   pure subroutine push_axes(list, item)
   !< Append `item` to `list` (an unallocated `list` is empty), through a temporary: see `push`.
   type(axes_object), allocatable, intent(inout) :: list(:)  !< List.
   type(axes_object),              intent(in)    :: item     !< New item.
   type(axes_object), allocatable                :: grown(:) !< List, one more.
   integer(I4P)                                  :: n        !< Items before the push.

   n = 0_I4P
   if (allocated(list)) n = size(list, kind=I4P)
   allocate(grown(n + 1_I4P))
   if (n > 0_I4P) grown(1_I4P:n) = list
   grown(n + 1_I4P) = item
   call move_alloc(grown, list)
   endsubroutine push_axes

   subroutine fail_axes(self, message)
   !< Stop with `message` when `self%abort_on_error` is true, else record the first error.
   class(axes_object), intent(inout) :: self    !< Panel.
   character(len=*),   intent(in)    :: message !< Error message.

   if (self%abort_on_error) error stop message
   if (self%err_stat == 0_I4P) then
      self%err_stat = 1_I4P
      self%err_msg = message
   endif
   endsubroutine fail_axes

endmodule foresight_axes
