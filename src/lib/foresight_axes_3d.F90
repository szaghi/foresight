!< foresight_axes_3d, 3D views, pm3d depth queue, contours, hidden3d, projections and map frames.
module foresight_axes_3d
!< foresight_axes_3d, 3D views, pm3d depth queue, contours, hidden3d, projections and map frames.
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

implicit none
private
public :: map_surfaces
public :: view3d_pm3d_marks
public :: z_marks
public :: view3d_scene
public :: scene_quads
public :: view3d_pm3d_quads
public :: has_depth_objects
public :: depth_objects
public :: box3d_quads
public :: polygon3d_quads
public :: zerror_quads
public :: zerror_line_color
public :: pm3d_surface_quads
public :: map_contourfill_slices
public :: map_contourfill_cb
public :: contourfill_slices
public :: pm3d_scan_order
public :: queue_init
public :: queue_add
public :: queue_tag
public :: queue_order
public :: queue_series
public :: queue_runs
public :: queue_sorted
public :: queue_append
public :: view3d_contours
public :: contour_label_series
public :: contour_series
public :: surface_contours
public :: contour_label
public :: pm3d_series
public :: map_depth_order
public :: map_geometry_of
public :: draw_map_frame
public :: draw_view3d_frame
public :: draw_titles_at3d
public :: view3d_label_offset
public :: view3d_place
public :: view3d_shape
public :: hidden_quads
public :: key3d_metrics
public :: map_key_entries
public :: key3d_origin
public :: view3d_zextent
public :: point_in_xy
public :: axis_middle
public :: corner_index
public :: corner_heights
public :: view3d_project
public :: project_series

contains
   subroutine map_surfaces(self)
   !< The series of a map view as drawn: the pm3d surfaces (`with pm3d`, or every surface with `set pm3d implicit`) as
   !< colored quadrangles (foresight_pm3d) before their surface, filled solid, unbordered, with crisp edges, colored by
   !< the palette over their corners' values (or in their `fc` color); each carries two lone points (not drawn) of the
   !< whole surface's color range, the color axis autoscaled on the data as gnuplot's. The surfaces themselves are drawn
   !< unless `unset surface`, a `with pm3d` item never.
   class(axes_state), intent(inout) :: self    !< Panel.
   type(series_object), allocatable  :: drawn(:) !< Series as drawn.
   type(series_object)               :: quads   !< Quadrangles of a surface.
   type(series_object)               :: blank   !< A series of default components (never assigned).
   real(R8P), allocatable            :: mx(:)   !< Mask polygons abscissae.
   real(R8P), allocatable            :: my(:)   !< Mask polygons ordinates.
   real(R8P), allocatable            :: lows(:), highs(:), mids(:) !< Slices of `with contourfill`.
   character(len=24), allocatable    :: scol(:) !< Their colors.
   real(R8P)                         :: zr(2)   !< z range of the slices.
   integer(I4P)                      :: s       !< Series counter.
   logical                           :: pm3d    !< A `with pm3d` item.

   call self%mask_polygons(mx, my)
   allocate(drawn(0))
   do s = 1_I4P, size(self%series, kind=I4P)
      pm3d = self%series(s)%style%with == WITH_PM3D
      if (self%series(s)%style%with == WITH_MASK) then
         ! a mask: not drawn, its key entry a text alone
         call push(drawn, self%series(s))
         cycle
      endif
      ! a `with pm3d` item is a surface (`unset surface` hides it, as gnuplot); the implicit pm3d of any surface is not
      if (allocated(self%series(s)%scans)) then
         if ((pm3d .and. self%view3d%surface .and. .not. self%series(s)%no_surface) .or. &
             (.not. pm3d .and. self%pm3d%implicit .and. self%series(s)%grid_scans > 1_I4P)) then
            if (self%series(s)%contourfill) then
               ! the slices from the z range (and the color axis) of the data, autoscaled as in a 3D view
               call map_contourfill_slices(self, lows, highs, mids, scol, zr)
               if (self%cfill_lt > 0_I4P) then
                  call pm3d_series(self%series(s), self%pm3d, self%xaxis, self%yaxis, self%zaxis, pm3d, &
                                   mx, my, quads, lows=lows, highs=highs, mids=mids, zrange=zr, slice_colors=scol)
               else
                  call pm3d_series(self%series(s), self%pm3d, self%xaxis, self%yaxis, self%zaxis, pm3d, &
                                   mx, my, quads, lows=lows, highs=highs, mids=mids, zrange=zr)
               endif
            else
               call pm3d_series(self%series(s), self%pm3d, self%xaxis, self%yaxis, self%zaxis, pm3d, mx, &
                                my, quads)
            endif
            call push(drawn, quads)
         endif
      endif
      if (.not. pm3d .and. .not. (allocated(self%series(s)%z) .and. .not. self%view3d%surface) .and. &
          .not. self%series(s)%no_surface) then
         if (allocated(self%series(s)%z) .and. (self%series(s)%style%draws_lines() .or. &
                                                 self%series(s)%style%draws_points())) then
            ! the lines and points of a surface where its height lies on the z axis, as gnuplot's map: a height the
            ! log axis cannot place, or out of the z range set, breaks the line (`splot 0` on `set log z` draws nothing)
            quads = self%series(s)
            call z_clip(quads)
            call push(drawn, quads)
         else
            call push(drawn, self%series(s))
         endif
      elseif (allocated(self%series(s)%title) .and. .not. (pm3d .and. self%view3d%surface .and. &
                                                           .not. self%series(s)%no_surface)) then
         ! a surface not drawn keeps its key entry, a text alone (gnuplot's)
         if (len(self%series(s)%title) > 0) then
            ! not series_object(): nvfortran 26.9's front end crashes on it (bug 30)
            quads = blank
            quads%title = self%series(s)%title
            quads%title_plain = self%series(s)%title_plain
            quads%key_blank = .true.
            quads%x = [real(R8P) :: ]
            quads%y = [real(R8P) :: ]
            quads%style = self%series(s)%style
            call push(drawn, quads)
         endif
      endif
      ! the contour lines of the surface (`set contour`), a series per level after it; or their labels (`with labels`)
      if (self%contour%on .and. allocated(self%series(s)%scans) .and. .not. self%series(s)%no_contours) then
         if (self%series(s)%grid_scans > 1_I4P) then
            if (self%series(s)%contour_labels) then
               call contour_label_series(self, s, drawn)
               ! in the map, plain labels at x, y
               if (allocated(drawn(size(drawn))%z) .and. drawn(size(drawn))%contour) deallocate(drawn(size(drawn))%z)
            else
               call contour_series(self, s, drawn)
            endif
         endif
      endif
   enddo
   call move_alloc(drawn, self%series)
   contains
      subroutine z_clip(one)
      !< The points of `one` whose height is undefined, not placeable on a log z axis or out of the z range set made
      !< undefined (NaN).
      type(series_object), intent(inout) :: one  !< Series.
      real(R8P)                          :: zlo  !< Lowest height kept.
      real(R8P)                          :: zhi  !< Highest height kept.
      logical                            :: bad  !< Point dropped.
      integer(I4P)                       :: i    !< Point counter.

      zlo = -huge(1.0_R8P)
      zhi = huge(1.0_R8P)
      associate(z => self%zaxis)
         if (z%min_fixed .and. z%max_fixed) then
            zlo = min(z%min_user, z%max_user)
            zhi = max(z%min_user, z%max_user)
         endif
         if (z%plot_min_fixed .and. z%plot_max_fixed) then
            zlo = min(z%plot_min, z%plot_max)
            zhi = max(z%plot_min, z%plot_max)
         endif
         do i = 1_I4P, min(size(one%z, kind=I4P), size(one%x, kind=I4P))
            bad = .not. ieee_is_finite(one%z(i))
            if (.not. bad .and. z%log) bad = one%z(i) <= 0.0_R8P
            if (.not. bad) bad = one%z(i) < zlo .or. one%z(i) > zhi
            if (bad) then
               one%x(i) = ieee_value(1.0_R8P, ieee_quiet_nan)
               one%y(i) = one%x(i)
            endif
         enddo
      endassociate
      endsubroutine z_clip
   endsubroutine map_surfaces


   subroutine view3d_pm3d_marks(self)
   !< The pm3d surfaces of a 3D view (`with pm3d` items, the surfaces of `set pm3d` implicit), before the axes are set
   !< up: each a pending copy (its quadrangles built once the view is known, view3d_pm3d_quads) after two lone points of
   !< its color range (the color axis autoscaled on them, its box drawn, as gnuplot's); an implicit one before its
   !< surface, as gnuplot's pm3d_draw_one, a `with pm3d` item in its place.
   class(axes_state), intent(inout) :: self     !< Panel.
   type(series_object), allocatable  :: drawn(:) !< Series as drawn.
   type(series_object)               :: marks    !< The color range of a surface.
   type(series_object)               :: pending  !< The surface, pending.
   type(series_object)               :: blank    !< A series of default components (never assigned).
   character(len=:), allocatable     :: line_color !< The line of a zerrorfill item.
   real(R8P), allocatable            :: c(:)     !< Color values.
   logical, allocatable              :: use(:)   !< Points autoscaling the color axis.
   real(R8P)                         :: nan      !< NaN.
   integer(I4P)                      :: s        !< Series counter.
   integer(I4P)                      :: k        !< A defined point.
   logical                           :: pm3d     !< A `with pm3d` item.
   logical                           :: any_pal  !< The palette used: the heights of every item autoscale the color axis.
   logical                           :: found    !< Marks built.

   nan = ieee_value(1.0_R8P, ieee_quiet_nan)
   ! gnuplot's plot3d: the height of every point of every item updates the color axis (STORE_AND_UPDATE_RANGE of the
   ! color, z by default); it matters once the palette colors something
   any_pal = .false.
   do s = 1_I4P, size(self%series, kind=I4P)
      if (self%series(s)%style%with == WITH_PM3D .or. self%series(s)%palette_mode > 0_I4P .or. &
          self%series(s)%contourfill) any_pal = .true.
      if (self%pm3d%implicit .and. self%series(s)%grid_scans > 1_I4P) any_pal = .true.
   enddo
   allocate(drawn(0))
   do s = 1_I4P, size(self%series, kind=I4P)
      ! splot with boxes, with polygons: pending (gnuplot's plot3d_boxes, plot3d_polygons)
      if ((self%series(s)%style%with == WITH_BOXES .or. self%series(s)%style%with == WITH_POLYGONS) .and. &
          allocated(self%series(s)%z) .and. allocated(self%series(s)%scans)) then
         if (any_pal .and. self%series(s)%palette_mode == 0_I4P) then
            call z_marks(self, self%series(s), blank, marks, found)
            if (found) call push(drawn, marks)
         endif
         pending = self%series(s)
         pending%pm3d_pending = .true.
         call push(drawn, pending)
         cycle
      endif
      ! zerrorfill: its quadrangles pending (with its key entry, a fill sample), then its line through z
      if (self%series(s)%zerrorfill .and. allocated(self%series(s)%zlow) .and. allocated(self%series(s)%zhigh)) then
         if (any_pal) then
            call z_marks(self, self%series(s), blank, marks, found)
            if (found) call push(drawn, marks)
         endif
         ! gnuplot's colors of zerrorfill ("backwards"): without `fc` the fill in the line color and the line in the
         ! fill's border color (black by default, the background without border); with `fc` the line in `lc`
         line_color = zerror_line_color(self%series(s))
         pending = self%series(s)
         pending%pm3d_pending = .true.
         pending%style%with = WITH_PM3D
         if (allocated(self%series(s)%style%color)) then
            if (.not. allocated(pending%style%fill_rgb)) pending%style%fill_rgb = self%series(s)%style%color
            if (len(pending%style%fill_rgb) == 0) pending%style%fill_rgb = self%series(s)%style%color
         endif
         pending%style%color = line_color
         call push(drawn, pending)
         pending = self%series(s)
         pending%style%color = line_color
         pending%zerrorfill = .false.
         deallocate(pending%zlow, pending%zhigh)
         pending%title = ''
         call push(drawn, pending)
         cycle
      endif
      pm3d = self%series(s)%style%with == WITH_PM3D
      if (allocated(self%series(s)%scans) .and. allocated(self%series(s)%z)) then
         if ((pm3d .and. self%view3d%surface .and. .not. self%series(s)%no_surface) .or. &
             (.not. pm3d .and. self%pm3d%implicit .and. self%series(s)%grid_scans > 1_I4P)) then
            c = self%series(s)%z
            if (allocated(self%series(s)%zvalues) .and. .not. self%series(s)%zvalues_rgb) then
               if (size(self%series(s)%zvalues) == size(self%series(s)%z)) c = self%series(s)%zvalues
            endif
            ! the color range over the points within the x, y and z ranges set (gnuplot's: the color of a point
            ! out of range does not autoscale the color axis)
            use = ieee_is_finite(c) .and. ieee_is_finite(self%series(s)%x) .and. ieee_is_finite(self%series(s)%y)
            do k = 1_I4P, size(c, kind=I4P)
               if (.not. use(k)) cycle
               use(k) = in_set_range(self%xaxis, self%series(s)%x(k)) .and. &
                        in_set_range(self%yaxis, self%series(s)%y(k)) .and. in_set_range(self%zaxis, self%series(s)%z(k))
            enddo
            do k = 1_I4P, size(c, kind=I4P)
               if (use(k)) exit
            enddo
            if (k <= size(c, kind=I4P)) then
               ! not series_object(): nvfortran 26.9's front end crashes on it (bug 30)
               marks = blank
               marks%style = self%series(s)%style
               marks%style%with = WITH_POLYGONS
               marks%x = [self%series(s)%x(k), nan, self%series(s)%x(k)]
               marks%y = [self%series(s)%y(k), nan, self%series(s)%y(k)]
               marks%zvalues = [minval(c, mask=use), nan, maxval(c, mask=use)]
               marks%palette_mode = 1_I4P
               marks%key_blank = .true.
               marks%title = ''
               call push(drawn, marks)
            endif
            pending = self%series(s)
            pending%pm3d_pending = .true.
            pending%style%with = WITH_PM3D
            if (.not. pm3d) pending%title = ''
            ! an implicit surface of `lc rgb variable` lines: its quadrangles in their packed colors
            if (.not. pm3d .and. allocated(self%series(s)%rgb_values)) then
               if (size(self%series(s)%rgb_values) == size(self%series(s)%z)) then
                  pending%zvalues = self%series(s)%rgb_values
                  pending%zvalues_rgb = .true.
               endif
            endif
            call push(drawn, pending)
            if (pm3d) cycle
            call push(drawn, self%series(s))
            cycle
         endif
      endif
      if (pm3d) cycle
      ! any other item: its heights on the color axis while the palette is used
      if (any_pal .and. self%series(s)%palette_mode == 0_I4P .and. allocated(self%series(s)%z)) then
         call z_marks(self, self%series(s), blank, marks, found)
         if (found) call push(drawn, marks)
      endif
      call push(drawn, self%series(s))
   enddo
   call move_alloc(drawn, self%series)
   endsubroutine view3d_pm3d_marks


   subroutine z_marks(self, one, blank, marks, found)
   !< Two lone points of the color range of the heights of `one` within the x, y and z ranges set (gnuplot's: a point
   !< out of range does not autoscale the color axis), as view3d_pm3d_marks's: invisible, keyless.
   class(axes_state),  intent(in)  :: self  !< Panel.
   type(series_object), intent(in)  :: one   !< The item.
   type(series_object), intent(in)  :: blank !< A series of default components.
   type(series_object), intent(out) :: marks !< The marks.
   logical,             intent(out)  :: found !< Some point in range.
   logical, allocatable             :: use(:) !< Points autoscaling the color axis.
   real(R8P)                        :: nan   !< NaN.
   integer(I4P)                     :: k     !< Point.

   found = .false.
   if (size(one%z) /= size(one%x) .or. size(one%z) /= size(one%y)) return
   nan = ieee_value(1.0_R8P, ieee_quiet_nan)
   use = ieee_is_finite(one%z) .and. ieee_is_finite(one%x) .and. ieee_is_finite(one%y)
   do k = 1_I4P, size(one%z, kind=I4P)
      if (.not. use(k)) cycle
      use(k) = in_set_range(self%xaxis, one%x(k)) .and. in_set_range(self%yaxis, one%y(k)) .and. &
               in_set_range(self%zaxis, one%z(k))
   enddo
   ! a loop, not findloc: nvfortran 26.9 rejects findloc of a logical array
   do k = 1_I4P, size(use, kind=I4P)
      if (use(k)) exit
   enddo
   if (k > size(use, kind=I4P)) return
   found = .true.
   marks = blank
   marks%style = one%style
   marks%style%with = WITH_POLYGONS
   marks%x = [one%x(k), nan, one%x(k)]
   marks%y = [one%y(k), nan, one%y(k)]
   marks%zvalues = [minval(one%z, mask=use), nan, maxval(one%z, mask=use)]
   marks%palette_mode = 1_I4P
   marks%key_blank = .true.
   marks%title = ''
   endsubroutine z_marks


   subroutine view3d_scene(self, f)
   !< The scene of a 3D view (foresight_scene3d), for the HTML viewer's mouse rotation: the base of the box and the z
   !< axis, the major ticks' labels and the axis labels, then each series' lines (its scans and, on a grid, the
   !< crossing curves; contours on the base at its height), points, circles and vectors. pm3d surfaces are added as
   !< they are colored (scene_quads). A sketch of the view: the static page stays foresight's drawing of the script's
   !< view.
   class(axes_state), intent(inout) :: self  !< Panel.
   type(view3d_frame), intent(in)    :: f     !< The view.
   real(R8P)                         :: xa(2), ya(2) !< The x and y ends (axis values).
   real(R8P)                         :: zb, zf, zc   !< Base, floor and ceiling heights (axis values).
   real(R8P)                         :: dy, dx   !< Label offsets off the box (axis values).
   real(R8P), allocatable            :: zs(:)    !< A series' heights.
   character(len=:), allocatable     :: color    !< A series' color.
   integer(I4P)                      :: s, k, j  !< Counters.
   integer(I4P)                      :: g, n     !< Grid scans, points per scan.
   real(R8P)                         :: r        !< A circle's radius [px].

   xa = merge(10.0_R8P**f%x, f%x, f%log(1))
   ya = merge(10.0_R8P**f%y, f%y, f%log(2))
   zb = merge(10.0_R8P**f%base_z, f%base_z, f%log(3))
   zf = merge(10.0_R8P**f%floor_z, f%floor_z, f%log(3))
   zc = merge(10.0_R8P**f%ceiling_z, f%ceiling_z, f%log(3))
   associate(sc => self%scene3d)
      ! the base of the box and the z axis
      call sc%add_line(f, [xa(1), xa(2), xa(2), xa(1), xa(1)], [ya(1), ya(1), ya(2), ya(2), ya(1)], &
                       [zb, zb, zb, zb, zb], 'black', 1.0_R8P, '')
      call sc%add_line(f, [f%zaxis_xy(1), f%zaxis_xy(1)], [f%zaxis_xy(2), f%zaxis_xy(2)], [zf, zc], 'black', 1.0_R8P, '')
      ! the major ticks' labels, off the box at the axes' places in the script's view
      dy = 0.08_R8P * (ya(2) - ya(1))
      dx = 0.08_R8P * (xa(2) - xa(1))
      if (allocated(self%xaxis%ticks)) then
         do k = 1_I4P, size(self%xaxis%ticks, kind=I4P)
            if (.not. self%xaxis%ticks(k)%major) cycle
            if (.not. allocated(self%xaxis%ticks(k)%label)) cycle
            call sc%add_text(f, self%xaxis%ticks(k)%label, self%xaxis%ticks(k)%value, &
                             f%xaxis_y - sign(dy, f%back_xy(2) - f%xaxis_y), zb, 'middle', '')
         enddo
      endif
      if (allocated(self%yaxis%ticks)) then
         do k = 1_I4P, size(self%yaxis%ticks, kind=I4P)
            if (.not. self%yaxis%ticks(k)%major) cycle
            if (.not. allocated(self%yaxis%ticks(k)%label)) cycle
            call sc%add_text(f, self%yaxis%ticks(k)%label, f%yaxis_x - sign(dx, f%back_xy(1) - f%yaxis_x), &
                             self%yaxis%ticks(k)%value, zb, 'middle', '')
         enddo
      endif
      if (allocated(self%zaxis%ticks)) then
         do k = 1_I4P, size(self%zaxis%ticks, kind=I4P)
            if (.not. self%zaxis%ticks(k)%major) cycle
            if (.not. allocated(self%zaxis%ticks(k)%label)) cycle
            call sc%add_text(f, self%zaxis%ticks(k)%label, f%zaxis_xy(1) - sign(dx, f%back_xy(1) - f%zaxis_xy(1)), &
                             f%zaxis_xy(2), self%zaxis%ticks(k)%value, 'end', '')
         enddo
      endif
      ! the series: lines and points (pm3d surfaces apart)
      do s = 1_I4P, size(self%series, kind=I4P)
         associate(one => self%series(s))
            if (.not. allocated(one%z)) cycle
            if (size(one%z) /= size(one%x) .or. size(one%y) /= size(one%x)) cycle
            if (one%style%with == WITH_PM3D) cycle
            zs = one%z
            if (one%contour_base) zs = zb
            color = 'black'
            if (allocated(one%style%color)) then
               if (len(one%style%color) > 0) color = one%style%color
            endif
            if (one%style%draws_lines() .and. self%view3d%surface) then
               if (allocated(one%scans)) then
                  do k = 1_I4P, size(one%scans, 2, kind=I4P)
                     associate(a => one%scans(1, k), b => one%scans(2, k))
                        if (b > a) call sc%add_line(f, one%x(a:b), one%y(a:b), zs(a:b), color, one%style%linewidth, '')
                     endassociate
                  enddo
                  ! a grid's crossing curves (gnuplot's iso-curves), scans of one length
                  g = one%grid_scans
                  if (g > 1_I4P) then
                     n = one%scans(2, 1) - one%scans(1, 1) + 1_I4P
                     if (all(one%scans(2, 1:g) - one%scans(1, 1:g) + 1_I4P == n)) then
                        do j = 0_I4P, n - 1_I4P
                           call sc%add_line(f, one%x(one%scans(1, 1:g) + j), one%y(one%scans(1, 1:g) + j), &
                                            zs(one%scans(1, 1:g) + j), color, one%style%linewidth, '')
                        enddo
                     endif
                  endif
               else
                  call sc%add_line(f, one%x, one%y, zs, color, one%style%linewidth, '')
               endif
            endif
            if (one%style%draws_points() .and. self%view3d%surface) then
               do k = 1_I4P, size(one%x, kind=I4P)
                  call sc%add_point(f, one%x(k), one%y(k), zs(k), color, &
                                    max(1.0_R8P, 0.5_R8P * one%style%point_diameter()))
               enddo
            endif
            ! circles: round points of their radius in the script's view [px] (2% of the plot width by default)
            if (one%style%with == WITH_CIRCLES .and. self%view3d%surface .and. allocated(one%radius)) then
               do k = 1_I4P, size(one%x, kind=I4P)
                  r = 0.0002_R8P * (f%bounds(2) - f%bounds(1))
                  if (ieee_is_finite(one%radius(k))) &
                     r = abs(one%radius(k)) * f%scale3d(1) * norm2(f%mat(1, 1:3)) * f%xscaler * 0.01_R8P
                  if (allocated(one%colors)) then
                     call sc%add_point(f, one%x(k), one%y(k), zs(k), trim(one%colors(k)), max(1.0_R8P, r))
                  else
                     call sc%add_point(f, one%x(k), one%y(k), zs(k), color, max(1.0_R8P, r))
                  endif
               enddo
            endif
            ! vectors: segments from the point to the tip
            if (one%style%with == WITH_VECTORS .and. self%view3d%surface .and. allocated(one%tips)) then
               do k = 1_I4P, size(one%x, kind=I4P)
                  if (allocated(one%ztips)) then
                     call sc%add_line(f, [one%x(k), one%tips(1, k)], [one%y(k), one%tips(2, k)], [zs(k), one%ztips(k)], &
                                      color, one%style%linewidth, '')
                  else
                     call sc%add_line(f, [one%x(k), one%tips(1, k)], [one%y(k), one%tips(2, k)], [zs(k), zs(k)], &
                                      color, one%style%linewidth, '')
                  endif
               enddo
            endif
         endassociate
      enddo
   endassociate
   endsubroutine view3d_scene


   subroutine scene_quads(self, s, f, p)
   !< The pm3d quadrangles of the surface `s` at the surface (gnuplot's pm3d_plot `at s`), in their palette colors, added
   !< to the scene of the view.
   class(axes_state),   intent(inout) :: self !< Panel.
   integer(I4P),         intent(in)    :: s    !< Surface.
   type(view3d_frame),   intent(in)    :: f    !< The view.
   type(palette_object), intent(in)    :: p    !< Effective palette.
   real(R8P), allocatable              :: c(:) !< Color values.
   real(R8P), allocatable              :: px(:), py(:), pz(:), pc(:) !< Polygons.
   logical, allocatable                :: inrange(:) !< Points kept.
   logical                             :: swap, back !< Scan order.
   character(len=24)                   :: fill !< A quadrangle's color.
   integer(I4P)                        :: r    !< Row.

   if (index(self%pm3d%at, 's') == 0) return
   associate(one => self%series(s))
      if (one%grid_scans < 2_I4P) return
      c = one%z
      if (allocated(one%zvalues)) then
         if (size(one%zvalues) == size(one%z)) c = one%zvalues
      endif
      inrange = ieee_is_finite(one%x) .and. ieee_is_finite(one%y) .and. ieee_is_finite(one%z)
      call pm3d_scan_order(self%pm3d, one, f, swap, back)
      call pm3d_polygons(one%x, one%y, one%z, c, one%scans, one%scan_sets, one%grid_scans, self%pm3d, inrange, px, py, &
                         pc, rgb=one%zvalues_rgb, pz=pz, swap_scans=swap, reverse_points=back)
      do r = 1_I4P, size(px, kind=I4P) - 4_I4P, 5_I4P
         if (.not. ieee_is_finite(pc(r))) cycle
         if (one%zvalues_rgb) then
            fill = packed_hex(pc(r))
         elseif (self%cbaxis%log .and. pc(r) <= 0.0_R8P) then
            fill = hex_color(p%rgb(merge(0.0_R8P, 1.0_R8P, self%cbaxis%lo < self%cbaxis%hi)))
         else
            fill = hex_color(p%rgb(self%cbaxis%to_unit(pc(r))))
         endif
         call self%scene3d%add_poly(f, px(r:r + 3), py(r:r + 3), pz(r:r + 3), trim(fill), '')
      enddo
   endassociate
   endsubroutine scene_quads


   subroutine view3d_pm3d_quads(self, f, p)
   !< The pm3d quadrangles of the pending surfaces of a 3D view (view3d_pm3d_marks), gnuplot's pm3d_plot: at the surface,
   !< the base and the top (`set pm3d at`, in its order), projected on the page; in gnuplot's order of the scans and of
   !< the points (pm3d_rearrange_part: `scansautomatic` by the depths of the first and last points, `scansforward`,
   !< `scansbackward`), each surface in its place; with `depthorder` the quadrangles of every surface sorted by their
   !< mean depth (`base`: of the base below them) and drawn after all the series (gnuplot's depth queue). Each is filled
   !< in its palette color (or `fc`, or `lc rgb variable`), outlined with `set pm3d border`. Module procedures only
   !< (nvfortran 26.9, bug 32: no internal procedure in a procedure growing arrays by move_alloc).
   class(axes_state),   intent(inout) :: self    !< Panel.
   type(view3d_frame),   intent(in)    :: f       !< The view.
   type(palette_object), intent(in)    :: p       !< Effective palette.
   type(series_object), allocatable    :: drawn(:) !< Series as drawn.
   type(series_object)                 :: quads   !< Quadrangles of a surface.
   type(pm3d_queue)                    :: q       !< The depth queue.
   real(R8P), allocatable              :: lows(:), highs(:), mids(:) !< Slices of `with contourfill`.
   character(len=24), allocatable      :: scol(:) !< Their colors.
   integer(I4P)                        :: n0      !< Queued before an item.
   integer(I4P)                        :: s       !< Series counter.
   logical                             :: depth   !< `depthorder`.

   depth = self%pm3d%direction == 3_I4P
   allocate(drawn(0))
   call queue_init(q)
   ! the depthorder polygons (`set object N polygon depthorder`) queued first, as gnuplot's
   if (depth) call depth_objects(self, f, q)
   do s = 1_I4P, size(self%series, kind=I4P)
      if (.not. self%series(s)%pm3d_pending) then
         call push(drawn, self%series(s))
         cycle
      endif
      n0 = q%n
      if (self%series(s)%style%with == WITH_BOXES) then
         ! its key entry apart (a fill sample, unbordered as gnuplot's), then its faces
         block
            type(series_object) :: keyed !< The key entry.

            call box3d_quads(self%pm3d, self%series(s), f, depth, self%xaxis, self%yaxis, self%zaxis, self%boxwidth, &
                             self%boxdepth, self%view3d%rot_x, self%view3d%rot_z, quads, keyed, q)
            if (len(keyed%title) > 0) call push(drawn, keyed)
         endblock
         ! queued in the item's own style (its fill border, gnuplot's BOXES in filled_polygon)
         if (q%n > n0) call queue_tag(q, n0, quads%style)
         if (depth) cycle
         call push(drawn, quads)
         cycle
      elseif (self%series(s)%style%with == WITH_POLYGONS) then
         call polygon3d_quads(self%pm3d, self%series(s), f, depth, self%view3d%rot_x, self%view3d%rot_z, quads, q)
      elseif (self%series(s)%zerrorfill) then
         call zerror_quads(self%pm3d, self%series(s), f, depth, quads, q)
      elseif (self%series(s)%contourfill) then
         call contourfill_slices(self, self%zaxis, self%cbaxis, p, lows, highs, mids, scol)
         call pm3d_surface_quads(self%pm3d, self%xaxis, self%yaxis, self%zaxis, self%cbaxis, self%series(s), f, p, &
                                 depth, self%view3d%rot_x, self%view3d%rot_z, quads, q, lows=lows, highs=highs, &
                                 slice_colors=scol)
      else
         if (self%scene_on) call scene_quads(self, s, f, series_palette(self, s, p))
         call pm3d_surface_quads(self%pm3d, self%xaxis, self%yaxis, self%zaxis, self%cbaxis, self%series(s), f, &
                                 series_palette(self, s, p), depth, self%view3d%rot_x, self%view3d%rot_z, quads, q)
      endif
      if (q%n > n0) call queue_tag(q, n0, quads%style)
      if (depth) then
         ! queued: its key entry kept in place, a text alone
         if (len(quads%title) == 0) cycle
         quads%x = [real(R8P) :: ]
         quads%y = [real(R8P) :: ]
         if (allocated(quads%colors)) deallocate(quads%colors)
      endif
      call push(drawn, quads)
   enddo
   if (depth .and. q%n > 0_I4P) call queue_runs(q, drawn)
   call move_alloc(drawn, self%series)
   endsubroutine view3d_pm3d_quads


   pure function has_depth_objects(self) result(yes)
   !< Whether the panel has depthorder polygons (`set object N polygon depthorder`).
   class(axes_state), intent(in) :: self !< Panel.
   logical                        :: yes  !< Some.
   integer(I4P)                   :: k    !< Counter.

   yes = .false.
   if (.not. allocated(self%objects)) return
   do k = 1_I4P, size(self%objects, kind=I4P)
      if (trim(self%objects(k)%layer) == 'depth') yes = .true.
   enddo
   endfunction has_depth_objects


   subroutine depth_objects(self, f, q)
   !< The depthorder polygons of a 3D view (`set object N polygon depthorder`) queued with the pm3d quadrangles, as
   !< gnuplot's do_polygon: their corners in the view (axis values or graph fractions), the mean depth of their corners,
   !< their fill color (`fc ls N`: line style N+1's on their back, gnuplot's pm3d_side), their fill style, outlined by
   !< `set pm3d border`. Up to 12 corners (gnuplot's).
   class(axes_state), intent(in)    :: self       !< Panel.
   type(view3d_frame), intent(in)    :: f          !< The view.
   type(pm3d_queue),   intent(inout) :: q          !< Depth queue.
   type(style_object)                :: st         !< A polygon's style.
   real(R8P)                         :: v(3, 12)   !< Its corners in the view.
   real(R8P)                         :: px(12), py(12) !< On the page.
   real(R8P)                         :: w(2)       !< A page position.
   real(R8P)                         :: dsum       !< Depth sum.
   character(len=24)                 :: color      !< Its color.
   integer(I4P)                      :: k, j, nv, n0 !< Counters.

   if (.not. allocated(self%objects)) return
   do k = 1_I4P, size(self%objects, kind=I4P)
      if (trim(self%objects(k)%layer) /= 'depth' .or. trim(self%objects(k)%kind) /= 'polygon') cycle
      if (.not. allocated(self%objects(k)%points)) cycle
      nv = size(self%objects(k)%points, kind=I4P)
      if (nv < 3_I4P .or. nv >= 12_I4P) cycle
      do j = 1_I4P, nv
         v(:, j) = view3d_xyz(f, coord3(self%objects(k)%points(j)%x, self%objects(k)%points(j)%sx, self%xaxis), &
                              coord3(self%objects(k)%points(j)%y, self%objects(k)%points(j)%sy, self%yaxis), &
                              coord3(self%objects(k)%points(j)%z, self%objects(k)%points(j)%sz, self%zaxis))
      enddo
      n0 = q%n
      ! closed, as gnuplot stores a polygon object (its first corner again at the end)
      if (any(v(:, nv) /= v(:, 1))) then
         nv = nv + 1_I4P
         v(:, nv) = v(:, 1)
      endif
      dsum = 0.0_R8P
      do j = 1_I4P, nv
         w = view3d_page(f, v(:, j), truncate=.true.)
         px(j) = w(1)
         py(j) = -w(2)
         dsum = dsum + v(3, j)
      enddo
      color = 'black'
      if (allocated(self%objects(k)%style%color)) color = self%objects(k)%style%color
      ! gnuplot's pm3d_side of the first three corners: the back in line style N+1's color
      if (allocated(self%objects(k)%back_color)) then
         if ((v(1, 2) - v(1, 1)) * (v(2, 3) - v(2, 1)) - (v(2, 2) - v(2, 1)) * (v(1, 3) - v(1, 1)) < 0.0_R8P) &
            color = self%objects(k)%back_color
      endif
      ! gnuplot's depth of a polygon: the mean of its corners (the closing one included)
      call queue_add(q, px(1:nv), py(1:nv), dsum / real(nv, R8P), color)
      st = self%objects(k)%style
      st%border = self%pm3d%border
      if (st%border) then
         st%border_color = trim(self%pm3d%border_color)
         st%linewidth = self%pm3d%border_lw
      endif
      call queue_tag(q, n0, st)
   enddo
   contains
      pure function coord3(value, system, axis) result(c)
      !< An axis value from a coordinate in `system` (`graph`: a fraction of the axis range).
      real(R8P),         intent(in) :: value  !< Coordinate.
      character(len=*),  intent(in) :: system !< System.
      type(axis_object), intent(in) :: axis   !< Axis.
      real(R8P)                     :: c      !< Axis value.

      c = value
      if (trim(system) == 'graph') c = axis%lo + value * (axis%hi - axis%lo)
      endfunction coord3
   endsubroutine depth_objects


   subroutine box3d_quads(pm, one, f, depth, xaxis, yaxis, zaxis, boxwidth, boxdepth, rot_x, rot_z, quads, keyed, q)
   !< The faces of `splot with boxes` (gnuplot's plot3d_boxes): for each point a front face from z = 0 (clipped to the z
   !< range) to its height, x the box width about it (`set boxwidth`, else 1), clipped to the x range; with `set
   !< boxdepth D` (`square`: the width scaled by the y and x ranges) its back, left, right and top faces, y +- D/2
   !< clipped to the y range. Each in the point's color (`lc variable`, `fc rgb variable`; lit with `set pm3d lighting`,
   !< gnuplot's illuminate_one_quadrangle) or the item's fill (else line) color, in its fill style, bordered by its fill
   !< border. Queued with `depth`, else sorted among themselves by the depth of their base (gnuplot's flush with
   !< base_sort). `keyed` the key entry: a fill sample alone.
   type(pm3d_object),              intent(in)    :: pm       !< pm3d settings.
   type(series_object),            intent(in)    :: one      !< The item.
   type(view3d_frame),             intent(in)    :: f        !< The view.
   logical,                        intent(in)    :: depth    !< Queued, not drawn in place.
   type(axis_object),              intent(in)    :: xaxis    !< x axis.
   type(axis_object),              intent(in)    :: yaxis    !< y axis.
   type(axis_object),              intent(in)    :: zaxis    !< z axis.
   real(R8P),                      intent(in)    :: boxwidth !< `set boxwidth`, 0 none.
   real(R8P),                      intent(in)    :: boxdepth !< `set boxdepth`, 0 none, -1 square.
   real(R8P),                      intent(in)    :: rot_x    !< View rotation about x [deg].
   real(R8P),                      intent(in)    :: rot_z    !< View rotation about z [deg].
   type(series_object),            intent(out)   :: quads    !< Its faces (in place).
   type(series_object),            intent(out)   :: keyed    !< Its key entry.
   type(pm3d_queue),               intent(inout) :: q        !< Depth queue.
   type(pm3d_queue)                              :: lq       !< The item's own queue.
   real(R8P)                                     :: fx(4), fy(4) !< A face on the page.
   character(len=24)                             :: fc       !< Its color.
   character(len=24)                             :: color    !< A box's color.
   real(R8P)                                     :: cx(4), cy(4), cz(4) !< A face.
   real(R8P)                                     :: dxl, dxh, dyl, dyh, zbase, dz, d, width !< A box.
   real(R8P)                                     :: xlo, xhi, ylo, yhi, zlo, zhi !< Axis ranges.
   real(R8P)                                     :: v(3)     !< View coordinates.
   real(R8P)                                     :: w(2)     !< Page position.
   real(R8P)                                     :: dsum     !< Depth sum.
   real(R8P)                                     :: vv(3, 4) !< Face corners in the view (lighting).
   integer(I4P)                                  :: i, k, nl, face, nfaces !< Counters.
   logical                                       :: column_color !< A color per point.

   xlo = min(xaxis%lo, xaxis%hi)
   xhi = max(xaxis%lo, xaxis%hi)
   ylo = min(yaxis%lo, yaxis%hi)
   yhi = max(yaxis%lo, yaxis%hi)
   zlo = min(zaxis%lo, zaxis%hi)
   zhi = max(zaxis%lo, zaxis%hi)
   width = merge(boxwidth, 1.0_R8P, boxwidth > 0.0_R8P)
   d = boxdepth
   if (boxdepth < 0.0_R8P) d = width * (yhi - ylo) / (xhi - xlo)
   nfaces = merge(5_I4P, 1_I4P, boxdepth /= 0.0_R8P)
   column_color = .false.
   if (allocated(one%colors)) column_color = size(one%colors) == size(one%x)
   call queue_init(lq)
   nl = 0_I4P
   do i = 1_I4P, size(one%x, kind=I4P)
      if (.not. (ieee_is_finite(one%x(i)) .and. ieee_is_finite(one%y(i)) .and. ieee_is_finite(one%z(i)))) cycle
      dxl = one%x(i) - width / 2.0_R8P
      dxh = one%x(i) + width / 2.0_R8P
      dyl = one%y(i)
      dyh = one%y(i)
      dz = one%z(i)
      ! out of the y range
      if ((dyl > ylo .and. dyl > yhi) .or. (dyl < ylo .and. dyl < yhi)) cycle
      if (boxdepth /= 0.0_R8P) then
         dyl = min(max(dyl - d / 2.0_R8P, ylo), yhi)
         dyh = min(max(dyh + d / 2.0_R8P, ylo), yhi)
      endif
      dxl = min(max(dxl, xlo), xhi)
      dxh = min(max(dxh, xlo), xhi)
      if (dxl == dxh .and. (dxl == xlo .or. dxl == xhi)) cycle
      zbase = min(max(0.0_R8P, zlo), zhi)
      color = 'black'
      if (allocated(one%style%color)) color = one%style%color
      if (allocated(one%style%fill_rgb)) then
         if (len(one%style%fill_rgb) > 0) color = one%style%fill_rgb
      endif
      if (column_color) color = one%colors(i)
      do face = 1_I4P, nfaces
         select case (face)
         case (1_I4P)
            cx = [dxl, dxl, dxh, dxh]
            cy = [dyl, dyl, dyl, dyl]
            cz = [zbase, dz, dz, zbase]
         case (2_I4P)
            cy = [dyh, dyh, dyh, dyh]
         case (3_I4P)
            cx = [dxl, dxl, dxl, dxl]
            cy = [dyl, dyl, dyh, dyh]
            cz = [zbase, dz, dz, zbase]
         case (4_I4P)
            cx = [dxh, dxh, dxh, dxh]
         case (5_I4P)
            cx = [dxl, dxl, dxh, dxh]
            cy = [dyl, dyh, dyh, dyl]
            cz = [dz, dz, dz, dz]
         endselect
         nl = nl + 1_I4P
         dsum = 0.0_R8P
         do k = 1_I4P, 4_I4P
            v = view3d_xyz(f, cx(k), cy(k), cz(k))
            vv(:, k) = v
            w = view3d_page(f, v, truncate=.true.)
            fx(k) = w(1)
            fy(k) = -w(2)
            ! the depth of the base below (gnuplot's flush with base_sort, or `depthorder base`)
            if (pm%base_sort .or. .not. depth) v = view3d_xyz(f, cx(k), cy(k), &
                                                         min(max(0.0_R8P, min(f%z(1), f%z(2))), max(f%z(1), f%z(2))), &
                                                         base=.true.)
            dsum = dsum + v(3)
         enddo
         fc = color
         ! a color per point lit (gnuplot's illuminate_one_quadrangle: the corners in the view)
         if (column_color .and. pm%strength > 0.0_R8P) then
            block
               integer(I4P) :: c3(3) !< Channels.
               logical      :: ok    !< Known.
               integer(I8P) :: code  !< Packed color.

               call named_color(trim(color(1:7)), c3, ok)
               if (ok) then
                  code = lit_color(real(c3, R8P) / 255.0_R8P, 0_I8P, vv(:, 1), vv(:, 2), vv(:, 3), vv(:, 4), pm, &
                                   f%scale3d, rot_x, rot_z)
                  fc = packed_hex(real(code, R8P))
                  if (len_trim(color) > 7) fc = trim(fc)//color(8:9)
               endif
            endblock
         endif
         call queue_add(lq, fx, fy, 0.25_R8P * dsum, fc)
      enddo
   enddo
   quads%style = one%style
   quads%style%with = WITH_POLYGONS
   if (quads%style%fill == FILL_EMPTY) then
      quads%style%fill = FILL_SOLID
      quads%style%density = 1.0_R8P
   endif
   ! a border of no color given is black (gnuplot's apply_pm3dcolor of a default colorspec)
   if (quads%style%border) then
      if (.not. allocated(quads%style%border_color)) then
         quads%style%border_color = 'black'
      elseif (len(quads%style%border_color) == 0) then
         quads%style%border_color = 'black'
      endif
   endif
   if (allocated(quads%style%fill_rgb)) deallocate(quads%style%fill_rgb)
   quads%crisp = .true.
   quads%key_blank = .true.
   quads%title = ''
   keyed%style = quads%style
   keyed%style%border = .false.
   keyed%style%fill_rgb = trim(color)
   if (lq%n > 0_I4P) keyed%style%fill_rgb = trim(lq%c(1))
   keyed%x = [real(R8P) :: ]
   keyed%y = [real(R8P) :: ]
   keyed%title = ''
   if (allocated(one%title)) keyed%title = one%title
   keyed%title_plain = one%title_plain
   if (depth) then
      call queue_append(q, lq)
   else
      call queue_sorted(lq, quads)
      quads%colors_kept = .true.
   endif
   quads%palette_mode = 0_I4P
   endsubroutine box3d_quads


   subroutine polygon3d_quads(pm, one, f, depth, rot_x, rot_z, quads, q)
   !< The polygons of `splot ... with polygons` (gnuplot's plot3d_polygons): each scan of the item (its blocks) one
   !< polygon, a triangle a quadrangle with its first corner again; in the first point's color (`lc variable`, `fc rgb
   !< variable`) or the fill color (`fc`, else the fill's border color: black by default), lit by `set pm3d lighting`
   !< (gnuplot's illuminate_one_quadrangle: its first 4 corners in the view); its depth the mean of its corners;
   !< queued with `depth`, else sorted among themselves.
   type(pm3d_object),   intent(in)    :: pm      !< pm3d settings.
   type(series_object), intent(in)    :: one     !< The item.
   type(view3d_frame),  intent(in)    :: f       !< The view.
   logical,             intent(in)    :: depth   !< Queued, not drawn in place.
   real(R8P),           intent(in)    :: rot_x   !< View rotation about x [deg].
   real(R8P),           intent(in)    :: rot_z   !< View rotation about z [deg].
   type(series_object), intent(out)   :: quads   !< Its polygons (in place).
   type(pm3d_queue),    intent(inout) :: q       !< Depth queue.
   type(pm3d_queue)                   :: lq      !< The item's own queue.
   real(R8P), allocatable             :: v(:,:)  !< Corners in the view.
   real(R8P), allocatable             :: px(:), py(:) !< On the page.
   real(R8P)                          :: w(2)    !< A page position.
   character(len=24)                  :: color   !< Fill color.
   character(len=24)                  :: pc      !< A polygon's color.
   integer(I4P)                       :: k, j, i1, nv, nc !< Counters.
   logical                            :: column_color !< A color per point.

   ! gnuplot's quad[0].c = fill_properties.border_color: `fc` (plot3d stores it there), else the fill's border color,
   ! black by default (not the line color), gnuplot's LT_NODRAW color without border
   color = 'black'
   if (.not. one%style%border) then
      color = '#fffffd'
   elseif (allocated(one%style%border_color)) then
      if (len(one%style%border_color) > 0) color = one%style%border_color
   endif
   if (allocated(one%style%fill_rgb)) then
      if (len(one%style%fill_rgb) > 0) color = one%style%fill_rgb
   endif
   column_color = .false.
   if (allocated(one%colors)) column_color = size(one%colors) == size(one%x)
   call queue_init(lq)
   do k = 1_I4P, size(one%scans, 2, kind=I4P)
      i1 = one%scans(1, k)
      nv = one%scans(2, k) - i1 + 1_I4P
      if (nv < 3_I4P) cycle
      nc = max(nv, 4_I4P)
      allocate(v(3, nc), px(nc), py(nc))
      do j = 1_I4P, nv
         v(:, j) = view3d_xyz(f, one%x(i1 + j - 1_I4P), one%y(i1 + j - 1_I4P), one%z(i1 + j - 1_I4P))
      enddo
      ! a triangle: gnuplot's degenerate quadrangle, its first corner again
      if (nv == 3_I4P) v(:, 4) = v(:, 1)
      do j = 1_I4P, nc
         w = view3d_page(f, v(:, j), truncate=.true.)
         px(j) = w(1)
         py(j) = -w(2)
      enddo
      pc = color
      if (column_color) pc = one%colors(i1)
      if (pm%strength > 0.0_R8P) then
         block
            integer(I4P) :: c3(3) !< Channels.
            logical      :: ok    !< Known.
            integer(I8P) :: code  !< Packed color.

            call named_color(trim(pc(1:7)), c3, ok)
            if (ok) then
               code = lit_color(real(c3, R8P) / 255.0_R8P, 0_I8P, v(:, 1), v(:, 2), v(:, 3), v(:, 4), pm, &
                                f%scale3d, rot_x, rot_z)
               if (len_trim(pc) > 7) then
                  pc = trim(packed_hex(real(code, R8P)))//pc(8:9)
               else
                  pc = packed_hex(real(code, R8P))
               endif
            endif
         endblock
      endif
      call queue_add(lq, px, py, sum(v(3, :)) / real(nc, R8P), pc)
      deallocate(v, px, py)
   enddo
   quads%style = one%style
   quads%style%with = WITH_POLYGONS
   if (quads%style%fill == FILL_EMPTY) then
      quads%style%fill = FILL_SOLID
      quads%style%density = 1.0_R8P
   endif
   if (allocated(quads%style%fill_rgb)) deallocate(quads%style%fill_rgb)
   quads%style%border = pm%border
   if (pm%border) then
      quads%style%border_color = trim(pm%border_color)
      quads%style%linewidth = pm%border_lw
   endif
   quads%crisp = .true.
   quads%title = ''
   if (allocated(one%title)) quads%title = one%title
   quads%title_plain = one%title_plain
   ! its key entry the title alone (gnuplot's do_3dkey draws no sample for POLYGONS)
   quads%key_blank = .true.
   if (depth) then
      call queue_append(q, lq)
      quads%x = [real(R8P) :: ]
      quads%y = [real(R8P) :: ]
   else
      call queue_sorted(lq, quads)
      quads%colors_kept = .true.
   endif
   quads%palette_mode = 0_I4P
   endsubroutine polygon3d_quads


   subroutine zerror_quads(pm, one, f, depth, quads, q)
   !< The quadrangles of `with zerrorfill` (gnuplot's plot3d_zerrorfill): between each two defined points of the item
   !< in turn, from their low ends to their high ones, in its fill color (`fc`, else its line color); appended to the
   !< depth queue with `depth` (`set pm3d depthorder`, its base too), else sorted among themselves by their mean depth
   !< (gnuplot flushes the queue after each zerrorfill item: later items cover earlier ones).
   type(pm3d_object),              intent(in)    :: pm      !< pm3d settings.
   type(series_object),            intent(in)    :: one     !< The item.
   type(view3d_frame),             intent(in)    :: f       !< The view.
   logical,                        intent(in)    :: depth   !< Queued, not drawn in place.
   type(series_object),            intent(out)   :: quads   !< Its quadrangles (in place).
   type(pm3d_queue),               intent(inout) :: q       !< Depth queue.
   type(pm3d_queue)                              :: lq      !< The item's own queue.
   real(R8P)                                     :: fx(4), fy(4) !< A quadrangle on the page.
   character(len=24)                             :: color   !< Fill color.
   real(R8P)                                     :: cx(4), cy(4), cz(4) !< A quadrangle.
   real(R8P)                                     :: v(3)    !< View coordinates.
   real(R8P)                                     :: w(2)    !< Page position.
   real(R8P)                                     :: dsum    !< Depth sum.
   integer(I4P)                                  :: i1, i2, k, n, nl !< Counters.

   color = 'black'
   if (allocated(one%style%color)) color = one%style%color
   if (allocated(one%style%fill_rgb)) then
      if (len(one%style%fill_rgb) > 0) color = one%style%fill_rgb
   endif
   n = size(one%x, kind=I4P)
   call queue_init(lq)
   nl = 0_I4P
   i1 = 0_I4P
   do i2 = 1_I4P, n
      if (.not. (ieee_is_finite(one%x(i2)) .and. ieee_is_finite(one%y(i2)) .and. ieee_is_finite(one%zlow(i2)) .and. &
                 ieee_is_finite(one%zhigh(i2)))) cycle
      if (i1 > 0_I4P) then
         ! gnuplot's corners: (i1, zlow), (i1, zhigh), (i2, zhigh), (i2, zlow)
         cx = [one%x(i1), one%x(i1), one%x(i2), one%x(i2)]
         cy = [one%y(i1), one%y(i1), one%y(i2), one%y(i2)]
         cz = [one%zlow(i1), one%zhigh(i1), one%zhigh(i2), one%zlow(i2)]
         nl = nl + 1_I4P
         dsum = 0.0_R8P
         do k = 1_I4P, 4_I4P
            v = view3d_xyz(f, cx(k), cy(k), cz(k))
            w = view3d_page(f, v, truncate=.true.)
            fx(k) = w(1)
            fy(k) = -w(2)
            if (pm%base_sort) v = view3d_xyz(f, cx(k), cy(k), &
                                             min(max(0.0_R8P, min(f%z(1), f%z(2))), max(f%z(1), f%z(2))), base=.true.)
            dsum = dsum + v(3)
         enddo
         call queue_add(lq, fx, fy, 0.25_R8P * dsum, color)
      endif
      i1 = i2
   enddo
   quads%style = one%style
   quads%style%with = WITH_POLYGONS
   if (quads%style%fill == FILL_EMPTY) then
      quads%style%fill = FILL_SOLID
      quads%style%density = 1.0_R8P
   endif
   if (allocated(quads%style%fill_rgb)) deallocate(quads%style%fill_rgb)
   quads%style%border = pm%border
   if (pm%border) then
      quads%style%border_color = trim(pm%border_color)
      quads%style%linewidth = pm%border_lw
   endif
   quads%crisp = .true.
   quads%title = ''
   if (allocated(one%title)) quads%title = one%title
   quads%title_plain = one%title_plain
   quads%style%fill_rgb = trim(color)
   quads%zerrorfill = .true.
   if (depth) then
      call queue_append(q, lq)
      quads%x = [real(R8P) :: ]
      quads%y = [real(R8P) :: ]
   else
      ! gnuplot's pm3d_depth_queue_flush of this item alone
      call queue_sorted(lq, quads)
      quads%colors_kept = .true.
   endif
   quads%palette_mode = 0_I4P
   endsubroutine zerror_quads


   function zerror_line_color(one) result(color)
   !< The color of the line of a zerrorfill item, gnuplot's (plot3d.c "ZERRORFILL is weird"): with a fill color (`fc`)
   !< its line color; else its fill's border color: black by default, the border's `lc`, the background without border
   !< (gnuplot's svg draws LT_NODRAW so).
   type(series_object), intent(in) :: one   !< The item.
   character(len=:), allocatable   :: color !< Line color.

   color = 'black'
   if (allocated(one%style%fill_rgb)) then
      if (len(one%style%fill_rgb) > 0) then
         if (allocated(one%style%color)) color = one%style%color
         return
      endif
   endif
   if (.not. one%style%border) then
      color = 'white'
   elseif (allocated(one%style%border_color)) then
      if (len(one%style%border_color) > 0) color = one%style%border_color
   endif
   endfunction zerror_line_color


   subroutine pm3d_surface_quads(pm, xaxis, yaxis, zaxis, cbaxis, one, f, p, depth, rot_x, rot_z, quads, q, lows, highs, &
                                 slice_colors)
   !< The pm3d quadrangles of the surface `one` in the view `f` (view3d_pm3d_quads): projected, in its colors (those
   !< at the surface lit with `set pm3d lighting`, gnuplot's apply_lighting_model), appended to the depth queue `q`
   !< with `depth`.
   type(pm3d_object),              intent(in)    :: pm      !< pm3d settings.
   type(axis_object),              intent(in)    :: xaxis   !< x axis.
   type(axis_object),              intent(in)    :: yaxis   !< y axis.
   type(axis_object),              intent(in)    :: zaxis   !< z axis.
   type(axis_object),              intent(in)    :: cbaxis  !< Color axis.
   type(series_object),            intent(in)    :: one     !< Surface.
   type(view3d_frame),             intent(in)    :: f       !< The view.
   type(palette_object),           intent(in)    :: p       !< Effective palette.
   logical,                        intent(in)    :: depth   !< Queued, not drawn in place.
   real(R8P),                      intent(in)    :: rot_x   !< View rotation about x [deg].
   real(R8P),                      intent(in)    :: rot_z   !< View rotation about z [deg].
   type(series_object),            intent(out)   :: quads   !< Its quadrangles (in place).
   type(pm3d_queue),               intent(inout) :: q       !< Depth queue.
   real(R8P),         optional,    intent(in)    :: lows(:) !< `with contourfill`: slice lows.
   real(R8P),         optional,    intent(in)    :: highs(:) !< Slice highs.
   character(len=24), optional,    intent(in)    :: slice_colors(:) !< Slice colors.
   real(R8P), allocatable                        :: c(:)    !< Color values of the points.
   real(R8P), allocatable                        :: px(:), py(:), pz(:), pc(:) !< Polygons.
   real(R8P), allocatable                        :: sx(:), sy(:), sz(:) !< Polygons at the surface.
   character(len=24), allocatable                :: scol(:) !< Their colors.
   integer(I4P), allocatable                     :: sl(:), src(:) !< Their slices and quadrangles (first rows).
   real(R8P), allocatable                        :: bx(:), by(:) !< Polygons at the base and top.
   character(len=24), allocatable                :: bcol(:) !< Their colors.
   integer(I4P), allocatable                     :: bsrc(:) !< Their quadrangles.
   real(R8P), allocatable                        :: lx(:), ly(:), lz(:) !< Polygons of an `at` letter.
   character(len=24), allocatable                :: lcol(:) !< Their colors.
   integer(I4P), allocatable                     :: lsrc(:) !< Their quadrangles.
   integer(I4P)                                  :: nv      !< Corners of a polygon.
   real(R8P), allocatable                        :: ux(:), uy(:) !< Projected polygons.
   character(len=24), allocatable                :: colors(:) !< Polygon colors.
   character(len=24), allocatable                :: lit(:)  !< Polygon colors at the surface (lit).
   logical                                       :: fill_lit !< The fill color lit.
   character(len=24), allocatable                :: all_colors(:) !< Colors of the rows drawn.
   logical, allocatable                          :: inrange(:) !< Points within the fixed ranges.
   real(R8P)                                     :: v(3)    !< View coordinates.
   real(R8P)                                     :: w(2)    !< Page position.
   real(R8P)                                     :: zat     !< Height of the base or top (linear space).
   real(R8P)                                     :: dsum    !< Depth sum of a quadrangle.
   logical                                       :: swap    !< Scans from the last.
   logical                                       :: back    !< Points from the last.
   integer(I4P)                                  :: a       !< `at` letter.
   integer(I4P)                                  :: r       !< Row.
   integer(I4P)                                  :: m       !< Rows written.
   integer(I4P)                                  :: m0      !< Rows before a letter.
   integer(I4P)                                  :: k       !< Counter.
   integer(I4P)                                  :: nat     !< Letters of `at`.

   c = one%z
   if (allocated(one%zvalues)) then
      if (size(one%zvalues) == size(one%z)) c = one%zvalues
   endif
   inrange = ieee_is_finite(one%x) .and. ieee_is_finite(one%y)
   do k = 1_I4P, size(inrange, kind=I4P)
      if (.not. inrange(k)) cycle
      if (xaxis%min_fixed .and. xaxis%max_fixed) inrange(k) = &
         one%x(k) >= min(xaxis%min_user, xaxis%max_user) .and. one%x(k) <= max(xaxis%min_user, xaxis%max_user)
      if (.not. inrange(k)) cycle
      if (yaxis%min_fixed .and. yaxis%max_fixed) inrange(k) = &
         one%y(k) >= min(yaxis%min_user, yaxis%max_user) .and. one%y(k) <= max(yaxis%min_user, yaxis%max_user)
      if (.not. inrange(k)) cycle
      if (zaxis%min_fixed .and. zaxis%max_fixed) inrange(k) = &
         one%z(k) >= min(zaxis%min_user, zaxis%max_user) .and. one%z(k) <= max(zaxis%min_user, zaxis%max_user)
   enddo
   call pm3d_scan_order(pm, one, f, swap, back)
   call pm3d_polygons(one%x, one%y, one%z, c, one%scans, one%scan_sets, one%grid_scans, pm, inrange, px, py, pc, &
                      rgb=one%zvalues_rgb, pz=pz, swap_scans=swap, reverse_points=back)
   ! the colors: packed ones, the fill color, or the palette over the color axis
   allocate(colors(size(pc)))
   do r = 1_I4P, size(pc, kind=I4P)
      colors(r) = ''
      if (.not. ieee_is_finite(pc(r))) cycle
      if (one%zvalues_rgb) then
         colors(r) = packed_hex(pc(r))
      elseif (cbaxis%log .and. pc(r) <= 0.0_R8P) then
         colors(r) = hex_color(p%rgb(merge(0.0_R8P, 1.0_R8P, cbaxis%lo < cbaxis%hi)))
      else
         colors(r) = hex_color(p%rgb(cbaxis%to_unit(pc(r))))
      endif
   enddo
   if (allocated(one%style%fill_rgb)) then
      if (len(one%style%fill_rgb) > 0) colors = one%style%fill_rgb
   endif
   ! `set pm3d lighting`: the quadrangles at the surface lit, from the corners gnuplot passes (A(i), A(i+1), B(i) of a
   ! quadrangle, rows 1, 4, 2; the first three of an interpolated one)
   lit = colors
   if (pm%strength > 0.0_R8P .and. index(pm%at, 's') > 0 .and. .not. present(lows)) then
      do r = 1_I4P, size(px, kind=I4P) - 4_I4P, 5_I4P
         if (.not. ieee_is_finite(px(r))) cycle
         block
            real(R8P)    :: base(3)      !< Unlit color, 0 to 1.
            integer(I8P) :: alpha        !< Transparency byte.
            integer(I8P) :: code         !< Packed color.
            real(R8P)    :: w0(3), w1(3), w2(3), w3(3) !< Corners (linear spaces).
            real(R8P)    :: g            !< Gray level.

            alpha = 0_I8P
            fill_lit = .false.
            if (allocated(one%style%fill_rgb)) fill_lit = len(one%style%fill_rgb) > 0
            if (fill_lit) then
               ! `fc COLOR`: its channels (gnuplot's color_from_fillcolor, an RGB color)
               block
                  integer(I4P) :: c(3) !< Channels.
                  logical      :: ok   !< Known.

                  call named_color(one%style%fill_rgb, c, ok)
                  if (.not. ok) cycle
                  base = real(c, R8P) / 255.0_R8P
               endblock
            elseif (.not. ieee_is_finite(pc(r))) then
               cycle
            elseif (one%zvalues_rgb) then
               code = iand(int(pc(r), I8P), int(z'FFFFFFFF', I8P))
               alpha = iand(code, int(z'FF000000', I8P))
               base = real([iand(ishft(code, -16), 255_I8P), iand(ishft(code, -8), 255_I8P), iand(code, 255_I8P)], &
                           R8P) / 255.0_R8P
            else
               if (cbaxis%log .and. pc(r) <= 0.0_R8P) then
                  g = merge(0.0_R8P, 1.0_R8P, cbaxis%lo < cbaxis%hi)
               else
                  g = min(1.0_R8P, max(0.0_R8P, cbaxis%to_unit(pc(r))))
               endif
               base = p%rgb1(g)
            endif
            w0 = corner(r)
            if (pm%interp(1) == 1_I4P .and. pm%interp(2) == 1_I4P) then
               w1 = corner(r + 3_I4P)
               w2 = corner(r + 1_I4P)
               w3 = corner(r + 2_I4P)
            else
               w1 = corner(r + 1_I4P)
               w2 = corner(r + 2_I4P)
               w3 = corner(r + 3_I4P)
            endif
            code = lit_color(base, alpha, w0, w1, w2, w3, pm, f%scale3d, rot_x, rot_z)
            lit(r:r + 3) = packed_hex(real(code, R8P))
         endblock
      enddo
   endif
   ! the polygons at the surface (`s`), each row with the first row of its quadrangle (its depth, its lighting):
   ! `with contourfill` the quadrangles clipped to each slice in turn, in its color lit from the quadrangle's corners;
   ! gnuplot's default `clip z` the quadrangles clipped to the z range (clip_filled_polygon); else the quadrangles.
   ! The base and the top (`b`, `t`) the quadrangles whole, unlit (those of the slices with contourfill).
   if (present(lows)) then
      call contourfill_polygons(px, py, pz, lows, highs, [zaxis%lo, zaxis%hi], sx, sy, sz, sl, src)
      allocate(scol(size(sx)), bcol(size(sx)))
      do r = 1_I4P, size(sx, kind=I4P)
         bcol(r) = ''
         if (sl(r) > 0_I4P) bcol(r) = slice_colors(sl(r))
      enddo
      scol = bcol
      if (pm%strength > 0.0_R8P .and. index(pm%at, 's') > 0) then
         r = 1_I4P
         do while (r <= size(sx, kind=I4P))
            if (sl(r) == 0_I4P) then
               r = r + 1_I4P
               cycle
            endif
            nv = 0_I4P
            do while (r + nv <= size(sx, kind=I4P))
               if (sl(r + nv) == 0_I4P) exit
               nv = nv + 1_I4P
            enddo
            block
               integer(I4P) :: c3(3) !< Channels.
               logical      :: ok    !< Known.
               integer(I8P) :: code  !< Packed color.
               integer(I4P) :: q     !< First row of the quadrangle.

               call named_color(trim(bcol(r)), c3, ok)
               if (ok) then
                  q = src(r)
                  if (pm%interp(1) == 1_I4P .and. pm%interp(2) == 1_I4P) then
                     code = lit_color(real(c3, R8P) / 255.0_R8P, 0_I8P, corner(q), corner(q + 3_I4P), &
                                      corner(q + 1_I4P), corner(q + 2_I4P), pm, f%scale3d, rot_x, rot_z)
                  else
                     code = lit_color(real(c3, R8P) / 255.0_R8P, 0_I8P, corner(q), corner(q + 1_I4P), &
                                      corner(q + 2_I4P), corner(q + 3_I4P), pm, f%scale3d, rot_x, rot_z)
                  endif
                  scol(r:r + nv - 1_I4P) = packed_hex(real(code, R8P))
               endif
            endblock
            r = r + nv
         enddo
      endif
   elseif (pm%clip_z) then
      call contourfill_polygons(px, py, pz, [min(zaxis%lo, zaxis%hi)], [max(zaxis%lo, zaxis%hi)], &
                                [zaxis%lo, zaxis%hi], sx, sy, sz, sl, src)
      allocate(scol(size(sx)))
      do r = 1_I4P, size(sx, kind=I4P)
         scol(r) = ''
         if (src(r) > 0_I4P) scol(r) = lit(src(r))
      enddo
   else
      sx = px
      sy = py
      sz = pz
      scol = lit
      allocate(src(size(px)))
      do r = 1_I4P, size(px, kind=I4P)
         src(r) = 0_I4P
         if (ieee_is_finite(px(r))) src(r) = r - modulo(r - 1_I4P, 5_I4P)
      enddo
   endif
   ! the base and the top: the quadrangles (the slices' polygons with contourfill), each its own source
   if (present(lows)) then
      bx = sx
      by = sy
      bsrc = src
   else
      bx = px
      by = py
      bcol = colors
      allocate(bsrc(size(px)))
      do r = 1_I4P, size(px, kind=I4P)
         bsrc(r) = 0_I4P
         if (ieee_is_finite(px(r))) bsrc(r) = r - modulo(r - 1_I4P, 5_I4P)
      enddo
   endif
   nat = len_trim(pm%at, kind=I4P)
   allocate(ux((size(sx) + size(bx)) * nat), uy((size(sx) + size(bx)) * nat), &
            all_colors((size(sx) + size(bx)) * nat))
   m = 0_I4P
   do a = 1_I4P, nat
      zat = 0.0_R8P
      if (pm%at(a:a) == 'b') zat = f%base_z
      if (pm%at(a:a) == 't') zat = f%ceiling_z
      if (pm%at(a:a) == 's') then
         lx = sx
         ly = sy
         lz = sz
         lcol = scol
         lsrc = src
      else
         lx = bx
         ly = by
         lcol = bcol
         lsrc = bsrc
      endif
      m0 = m
      do r = 1_I4P, size(lx, kind=I4P)
         m = m + 1_I4P
         all_colors(m) = lcol(r)
         if (.not. ieee_is_finite(lx(r))) then
            ux(m) = lx(r)
            uy(m) = lx(r)
            cycle
         endif
         if (pm%at(a:a) == 's') then
            v = view3d_xyz(f, lx(r), ly(r), lz(r))
         else
            v = view3d_xyz(f, lx(r), ly(r), zat, base=.true.)
         endif
         w = view3d_page(f, v, truncate=.true.)
         ux(m) = w(1)
         uy(m) = -w(2)
      enddo
      if (.not. depth) cycle
      ! queued with the mean depth of the corners of their quadrangle (unclipped, as gnuplot's; of the base below them
      ! with `base`)
      r = 1_I4P
      do while (r <= size(lx, kind=I4P))
         if (.not. ieee_is_finite(lx(r))) then
            r = r + 1_I4P
            cycle
         endif
         nv = 0_I4P
         do while (r + nv <= size(lx, kind=I4P))
            if (.not. ieee_is_finite(lx(r + nv))) exit
            nv = nv + 1_I4P
         enddo
         dsum = 0.0_R8P
         do k = lsrc(r), lsrc(r) + 3_I4P
            if (pm%base_sort) then
               v = view3d_xyz(f, px(k), py(k), min(max(0.0_R8P, min(f%z(1), f%z(2))), max(f%z(1), f%z(2))), &
                              base=.true.)
            elseif (pm%at(a:a) == 's') then
               v = view3d_xyz(f, px(k), py(k), pz(k))
            else
               v = view3d_xyz(f, px(k), py(k), zat, base=.true.)
            endif
            dsum = dsum + v(3)
         enddo
         call queue_add(q, ux(m0 + r:m0 + r + nv - 1), uy(m0 + r:m0 + r + nv - 1), 0.25_R8P * dsum, &
                        all_colors(m0 + r))
         r = r + nv
      enddo
   enddo
   quads%style = one%style
   quads%style%with = WITH_POLYGONS
   quads%style%fill = FILL_SOLID
   quads%style%density = 1.0_R8P
   ! the colors per quadrangle (a fill color among them, lit or not)
   if (allocated(quads%style%fill_rgb)) deallocate(quads%style%fill_rgb)
   quads%style%border = pm%border
   if (pm%border) then
      quads%style%border_color = trim(pm%border_color)
      quads%style%linewidth = pm%border_lw
   endif
   quads%crisp = .true.
   quads%key_blank = .true.
   quads%title = ''
   if (allocated(one%title)) quads%title = one%title
   quads%title_plain = one%title_plain
   quads%x = ux(1:m)
   quads%y = uy(1:m)
   allocate(quads%colors(m))
   if (m > 0_I4P) quads%colors(1:m) = all_colors(1:m)
   quads%colors_kept = .true.
   quads%palette_mode = 0_I4P
   contains
      pure function corner(row) result(w)
      !< The polygon corner at `row`, in the linear spaces of the axes.
      integer(I4P), intent(in) :: row  !< Row.
      real(R8P)                :: w(3) !< Corner.

      w = [view3d_lin(px(row), f%log(1)), view3d_lin(py(row), f%log(2)), view3d_lin(pz(row), f%log(3))]
      endfunction corner
   endsubroutine pm3d_surface_quads


   subroutine map_contourfill_slices(self, lows, highs, mids, colors, zr)
   !< The slices of `with contourfill` in a map view (contourfill_slices): the z axis autoscaled on the heights as in a
   !< 3D view (one local axis per procedure: nvfortran 26.9, bug 26).
   class(axes_state),             intent(in)  :: self      !< Panel.
   real(R8P), allocatable,         intent(out) :: lows(:)   !< Slice lows.
   real(R8P), allocatable,         intent(out) :: highs(:)  !< Slice highs.
   real(R8P), allocatable,         intent(out) :: mids(:)   !< Slice color values.
   character(len=24), allocatable, intent(out) :: colors(:) !< Slice colors.
   real(R8P),                      intent(out) :: zr(2)     !< z axis range.
   type(axis_object)                           :: za        !< z axis.
   logical                                     :: found     !< Any height.

   call view3d_zextent(self%series, self%zaxis%log, self%xaxis, self%yaxis, zr, found)
   za = self%zaxis
   call za%setup(zr(1), zr(2), found, 400.0_R8P)
   call map_contourfill_cb(self, za, lows, highs, mids, colors)
   zr = [za%lo, za%hi]
   endsubroutine map_contourfill_slices


   subroutine map_contourfill_cb(self, za, lows, highs, mids, colors)
   !< The slices of `with contourfill` in a map view, its color axis autoscaled on the heights (map_contourfill_slices).
   class(axes_state),             intent(in)  :: self      !< Panel.
   type(axis_object),              intent(in)  :: za        !< z axis, set up.
   real(R8P), allocatable,         intent(out) :: lows(:)   !< Slice lows.
   real(R8P), allocatable,         intent(out) :: highs(:)  !< Slice highs.
   real(R8P), allocatable,         intent(out) :: mids(:)   !< Slice color values.
   character(len=24), allocatable, intent(out) :: colors(:) !< Slice colors.
   type(axis_object)                           :: ca        !< Color axis.
   real(R8P)                                   :: zr(2)     !< z extent.
   logical                                     :: found     !< Any height.

   call view3d_zextent(self%series, self%zaxis%log, self%xaxis, self%yaxis, zr, found)
   ca = self%cbaxis
   call ca%setup(zr(1), zr(2), found, 400.0_R8P)
   call contourfill_slices(self, za, ca, effective_palette(self%palette, ''), lows, highs, mids, colors)
   endsubroutine map_contourfill_cb


   subroutine contourfill_slices(self, za, ca, p, lows, highs, mids, colors)
   !< The z slices of `with contourfill` and their colors (gnuplot's plot3d_contourfill, `set contourfill`): `auto N`
   !< equal slices of the z range of `za`; `ztics` (`cbtics`) from each major tick of `za` (`ca`) within the z range to
   !< the next; each in the palette color of its middle on the color axis `ca` (`firstlinetype N`: of linetypes N,
   !< N+1, ...).
   class(axes_state),             intent(in)  :: self      !< Panel.
   type(axis_object),              intent(in)  :: za        !< z axis, set up.
   type(axis_object),              intent(in)  :: ca        !< Color axis, set up.
   type(palette_object),           intent(in)  :: p         !< Effective palette.
   real(R8P), allocatable,         intent(out) :: lows(:)   !< Slice lows.
   real(R8P), allocatable,         intent(out) :: highs(:)  !< Slice highs.
   real(R8P), allocatable,         intent(out) :: mids(:)   !< Slice color values.
   character(len=24), allocatable, intent(out) :: colors(:) !< Slice colors.
   real(R8P), allocatable                      :: tics(:)   !< Ticks within the range.
   real(R8P)                                   :: zlo, zhi  !< z range.
   integer(I4P)                                :: k         !< Counter.

   zlo = min(za%lo, za%hi)
   zhi = max(za%lo, za%hi)
   allocate(tics(0))
   if (self%cfill_mode == 1_I4P .and. allocated(za%ticks)) then
      do k = 1_I4P, size(za%ticks, kind=I4P)
         if (za%ticks(k)%major .and. za%ticks(k)%value >= zlo .and. za%ticks(k)%value <= zhi) &
            tics = [tics, za%ticks(k)%value]
      enddo
   elseif (self%cfill_mode == 2_I4P .and. allocated(ca%ticks)) then
      do k = 1_I4P, size(ca%ticks, kind=I4P)
         if (ca%ticks(k)%major .and. ca%ticks(k)%value >= zlo .and. ca%ticks(k)%value <= zhi) &
            tics = [tics, ca%ticks(k)%value]
      enddo
   endif
   call contour_slices(self%cfill_mode, self%cfill_n, zlo, zhi, tics, lows, highs, mids)
   allocate(colors(size(mids)))
   do k = 1_I4P, size(mids, kind=I4P)
      if (self%cfill_lt > 0_I4P) then
         colors(k) = default_color(self%cfill_lt + k - 1_I4P, self%linecolors)
      else
         colors(k) = hex_color(p%rgb(min(1.0_R8P, max(0.0_R8P, ca%to_unit(mids(k))))))
      endif
   enddo
   endsubroutine contourfill_slices


   pure subroutine pm3d_scan_order(pm, one, f, swap, back)
   !< gnuplot's order of the scans and points of the surface `one` (pm3d_rearrange_part) over its list of scans, the
   !< file's last first for data (and the library's grids), in sampling order for a script's functions
   !< (`sampled_scans`): `scansforward` the list reversed, `scansbackward` and `depthorder` the list's;
   !< `scansautomatic` from the depths (at the floor) of the first and last defined points of the list's first scan
   !< (points from the last when the last lies no farther) and of the list's last scan at that point (the list reversed
   !< when it lies no nearer; from 3 scans, else the list's order).
   type(pm3d_object),   intent(in)  :: pm   !< pm3d settings.
   type(series_object), intent(in)  :: one  !< Surface.
   type(view3d_frame),  intent(in)  :: f    !< The view.
   logical,             intent(out) :: swap !< Scans from the last.
   logical,             intent(out) :: back !< Points from the last.
   integer(I4P)                     :: g    !< Grid scans.
   integer(I4P)                     :: j    !< Position in gnuplot's list.
   integer(I4P)                     :: sa   !< Scan A (the list's j-th).
   integer(I4P)                     :: sb   !< Scan B (the list's last).
   integer(I4P)                     :: from !< First defined point of scan A.
   integer(I4P)                     :: last !< Last defined point of scan A.
   integer(I4P)                     :: i    !< Point.
   integer(I4P)                     :: cnt  !< Points of scan A, less one.
   logical                          :: listed !< gnuplot's scan_array in its list's order (else reversed).
   real(R8P)                        :: va(3), va2(3), vb(3) !< View coordinates.

   back = .false.
   g = one%grid_scans
   ! scan k of the list: the series' g+1-k for data, its k for functions; the list's order is "from the last" for data
   select case (pm%direction)
   case (1_I4P)
      listed = .false.
   case (2_I4P, 3_I4P)
      listed = .true.
   case default
      listed = .true.
      do j = 1_I4P, g
         sa = merge(j, g + 1_I4P - j, one%sampled_scans)
         cnt = one%scans(2, sa) - one%scans(1, sa)
         if (cnt <= 0_I4P) cycle
         from = -1_I4P
         do i = one%scans(1, sa), one%scans(2, sa)
            if (ieee_is_finite(one%x(i)) .and. ieee_is_finite(one%y(i))) then
               from = i
               exit
            endif
         enddo
         if (from < 0_I4P) cycle
         last = from
         do i = one%scans(2, sa), from + 1_I4P, -1_I4P
            if (ieee_is_finite(one%x(i)) .and. ieee_is_finite(one%y(i))) then
               last = i
               exit
            endif
         enddo
         if (.not. (real(last - from, R8P) > real(cnt, R8P) * 0.1_R8P)) cycle
         va = view3d_xyz(f, one%x(from), one%y(from), f%floor_z, base=.true.)
         va2 = view3d_xyz(f, one%x(last), one%y(last), f%floor_z, base=.true.)
         back = .not. (va2(3) > va(3))
         ! gnuplot compares with the list's last scan while at least 3 scans are left (len2 >= 3)
         if (g - j + 1_I4P < 3_I4P) cycle
         sb = merge(g, 1_I4P, one%sampled_scans)
         i = one%scans(1, sb) + (from - one%scans(1, sa))
         do while (i <= one%scans(2, sb))
            if (ieee_is_finite(one%x(i)) .and. ieee_is_finite(one%y(i))) exit
            i = i + 1_I4P
         enddo
         if (i > one%scans(2, sb)) cycle
         vb = view3d_xyz(f, one%x(i), one%y(i), f%floor_z, base=.true.)
         listed = vb(3) > va(3)
         exit
      enddo
   endselect
   swap = listed .neqv. one%sampled_scans
   endsubroutine pm3d_scan_order


   pure subroutine queue_init(q)
   !< An empty depth queue.
   type(pm3d_queue), intent(out) :: q !< Queue.

   allocate(q%x(64), q%y(64), q%off(17), q%d(16), q%c(16), q%s(16), q%styles(0))
   q%off(1) = 1_I4P
   q%n = 0_I4P
   q%nv = 0_I4P
   endsubroutine queue_init


   pure subroutine queue_add(q, px, py, depth, color)
   !< A polygon `px`, `py` [px] of `depth` in `color` queued (its style set by queue_tag); the arrays grown by doubling,
   !< through temporaries (nvfortran 26.9, bug 31).
   type(pm3d_queue),  intent(inout) :: q      !< Queue.
   real(R8P),         intent(in)    :: px(:)  !< Corner abscissae.
   real(R8P),         intent(in)    :: py(:)  !< Corner ordinates.
   real(R8P),         intent(in)    :: depth  !< Depth.
   character(len=*),  intent(in)    :: color  !< Color.
   real(R8P), allocatable           :: tr(:)  !< Temporary.
   integer(I4P), allocatable        :: ti(:)  !< Temporary.
   character(len=24), allocatable   :: tc(:)  !< Temporary.
   integer(I4P)                     :: k      !< Corners.
   integer(I4P)                     :: m      !< New size.

   k = size(px, kind=I4P)
   if (q%nv + k > size(q%x)) then
      m = max(2_I4P * size(q%x, kind=I4P), q%nv + k)
      allocate(tr(m))
      tr(1:q%nv) = q%x(1:q%nv)
      deallocate(q%x)
      allocate(q%x(m))
      q%x(1:q%nv) = tr(1:q%nv)
      tr(1:q%nv) = q%y(1:q%nv)
      deallocate(q%y)
      allocate(q%y(m))
      q%y(1:q%nv) = tr(1:q%nv)
   endif
   if (q%n + 1_I4P > size(q%d)) then
      m = 2_I4P * size(q%d, kind=I4P)
      if (allocated(tr)) deallocate(tr)
      allocate(tr(m), ti(m + 1), tc(m))
      tr(1:q%n) = q%d(1:q%n)
      deallocate(q%d)
      allocate(q%d(m))
      q%d(1:q%n) = tr(1:q%n)
      ti(1:q%n + 1) = q%off(1:q%n + 1)
      deallocate(q%off)
      allocate(q%off(m + 1))
      q%off(1:q%n + 1) = ti(1:q%n + 1)
      ti(1:q%n) = q%s(1:q%n)
      deallocate(q%s)
      allocate(q%s(m))
      q%s(1:q%n) = ti(1:q%n)
      tc(1:q%n) = q%c(1:q%n)
      deallocate(q%c)
      allocate(q%c(m))
      q%c(1:q%n) = tc(1:q%n)
   endif
   q%x(q%nv + 1:q%nv + k) = px
   q%y(q%nv + 1:q%nv + k) = py
   q%nv = q%nv + k
   q%n = q%n + 1_I4P
   q%off(q%n + 1) = q%nv + 1_I4P
   q%d(q%n) = depth
   q%c(q%n) = color
   q%s(q%n) = 0_I4P
   endsubroutine queue_add


   pure subroutine queue_tag(q, n0, style)
   !< The polygons queued after the first `n0` in `style` (appended to the styles, through temporaries).
   type(pm3d_queue),   intent(inout) :: q     !< Queue.
   integer(I4P),       intent(in)    :: n0    !< Queued before.
   type(style_object), intent(in)    :: style !< Their style.
   type(style_object), allocatable   :: ts(:) !< Temporary.
   integer(I4P)                      :: k     !< Counter.

   ! a style that looks the same reused: the polygons of items alike drawn as one run
   do k = 1_I4P, size(q%styles, kind=I4P)
      if (q%styles(k)%fill /= style%fill .or. q%styles(k)%pattern /= style%pattern .or. &
          (q%styles(k)%border .neqv. style%border) .or. q%styles(k)%dashtype /= style%dashtype) cycle
      if (q%styles(k)%density /= style%density .or. q%styles(k)%linewidth /= style%linewidth) cycle
      if (q%styles(k)%stroke_color() /= style%stroke_color()) cycle
      q%s(n0 + 1:q%n) = k
      return
   enddo
   allocate(ts(size(q%styles) + 1))
   do k = 1_I4P, size(q%styles, kind=I4P)
      ts(k) = q%styles(k)
   enddo
   ts(size(ts)) = style
   deallocate(q%styles)
   allocate(q%styles(size(ts)))
   do k = 1_I4P, size(ts, kind=I4P)
      q%styles(k) = ts(k)
   enddo
   q%s(n0 + 1:q%n) = size(q%styles, kind=I4P)
   endsubroutine queue_tag


   pure subroutine queue_order(q, order)
   !< The queued polygons by depth, farthest first (gnuplot's compare_quadrangles; stable on ties: insertion).
   type(pm3d_queue),          intent(in)  :: q        !< Queue.
   integer(I4P), allocatable, intent(out) :: order(:) !< Sorted order.
   integer(I4P)                           :: i, j, t  !< Counters.

   allocate(order(q%n))
   do i = 1_I4P, q%n
      order(i) = i
   enddo
   do i = 2_I4P, q%n
      t = order(i)
      j = i - 1_I4P
      do while (j >= 1_I4P)
         if (q%d(order(j)) <= q%d(t)) exit
         order(j + 1_I4P) = order(j)
         j = j - 1_I4P
      enddo
      order(j + 1_I4P) = t
   enddo
   endsubroutine queue_order


   pure subroutine queue_series(q, order, first, last, run)
   !< The sorted polygons `first` to `last` of `order` as one series of polygons (corners and a NaN row each, each row
   !< its polygon's color).
   type(pm3d_queue),    intent(in)    :: q        !< Queue.
   integer(I4P),        intent(in)    :: order(:) !< Sorted order.
   integer(I4P),        intent(in)    :: first    !< First.
   integer(I4P),        intent(in)    :: last     !< Last.
   type(series_object), intent(inout) :: run      !< Polygons.
   integer(I4P)                       :: i, k, m, t !< Counters.

   m = 0_I4P
   do i = first, last
      t = order(i)
      m = m + q%off(t + 1) - q%off(t) + 1_I4P
   enddo
   allocate(run%x(m), run%y(m), run%colors(m))
   m = 0_I4P
   do i = first, last
      t = order(i)
      do k = q%off(t), q%off(t + 1) - 1_I4P
         m = m + 1_I4P
         run%x(m) = q%x(k)
         run%y(m) = q%y(k)
         run%colors(m) = q%c(t)
      enddo
      m = m + 1_I4P
      run%x(m) = ieee_value(1.0_R8P, ieee_quiet_nan)
      run%y(m) = ieee_value(1.0_R8P, ieee_quiet_nan)
      run%colors(m) = q%c(t)
   enddo
   endsubroutine queue_series


   subroutine queue_runs(q, drawn)
   !< The queue sorted by depth appended to `drawn` as series of polygons, a new one where the style changes (each
   !< polygon its item's fill and border).
   type(pm3d_queue),                 intent(in)    :: q        !< Queue.
   type(series_object), allocatable, intent(inout) :: drawn(:) !< Series as drawn.
   type(series_object)                             :: run      !< A run of one style.
   type(series_object)                             :: blank    !< Default components (never assigned).
   integer(I4P), allocatable                       :: order(:) !< Sorted order.
   integer(I4P)                                    :: first, last !< A run.

   call queue_order(q, order)
   first = 1_I4P
   do while (first <= q%n)
      last = first
      do while (last < q%n)
         if (q%s(order(last + 1_I4P)) /= q%s(order(first))) exit
         last = last + 1_I4P
      enddo
      run = blank
      call queue_series(q, order, first, last, run)
      if (q%s(order(first)) > 0_I4P) run%style = q%styles(q%s(order(first)))
      run%style%with = WITH_POLYGONS
      if (run%style%fill == FILL_EMPTY) then
         run%style%fill = FILL_SOLID
         run%style%density = 1.0_R8P
      endif
      if (allocated(run%style%fill_rgb)) deallocate(run%style%fill_rgb)
      run%crisp = .true.
      run%key_blank = .true.
      run%title = ''
      run%colors_kept = .true.
      run%palette_mode = 0_I4P
      call push(drawn, run)
      first = last + 1_I4P
   enddo
   endsubroutine queue_runs


   pure subroutine queue_sorted(q, run)
   !< The queue (one item's) sorted by depth as one series of polygons (gnuplot's flush of a zerrorfill or boxes item).
   type(pm3d_queue),    intent(in)    :: q     !< Queue.
   type(series_object), intent(inout) :: run   !< Polygons.
   integer(I4P), allocatable          :: order(:) !< Sorted order.

   call queue_order(q, order)
   call queue_series(q, order, 1_I4P, q%n, run)
   endsubroutine queue_sorted


   pure subroutine queue_append(q, local)
   !< The polygons of `local` queued in `q`.
   type(pm3d_queue), intent(inout) :: q     !< Queue.
   type(pm3d_queue), intent(in)    :: local !< An item's queue.
   integer(I4P)                    :: k     !< Counter.

   do k = 1_I4P, local%n
      call queue_add(q, local%x(local%off(k):local%off(k + 1) - 1), local%y(local%off(k):local%off(k + 1) - 1), &
                     local%d(k), local%c(k))
   enddo
   endsubroutine queue_append


   subroutine view3d_contours(self)
   !< The contour lines of the surfaces of a 3D view as lines with their heights after each surface (contour_series):
   !< on the base plane (`set contour base`, moved to it once the view is set up), on the surface (`surface`), or both
   !< (the base ones keeping the key entries).
   class(axes_state), intent(inout) :: self     !< Panel.
   type(series_object), allocatable  :: drawn(:) !< Series as drawn.
   type(series_object)               :: one      !< A surface contour of `both`.
   integer(I4P)                      :: s        !< Series counter.
   integer(I4P)                      :: first    !< First contour series of a surface.
   integer(I4P)                      :: k        !< Counter.

   allocate(drawn(0))
   do s = 1_I4P, size(self%series, kind=I4P)
      call push(drawn, self%series(s))
      if (.not. allocated(self%series(s)%scans) .or. self%series(s)%no_contours) cycle
      if (self%series(s)%grid_scans < 2_I4P) cycle
      if (self%series(s)%contour_labels) then
         call contour_label_series(self, s, drawn)
         cycle
      endif
      first = size(drawn, kind=I4P) + 1_I4P
      call contour_series(self, s, drawn, heights=.true.)
      if (self%contour%place == 'surface') cycle
      do k = first, size(drawn, kind=I4P)
         drawn(k)%contour_base = .true.
      enddo
      if (self%contour%place == 'both') then
         ! the surface ones too, without key entries
         do k = first, size(drawn, kind=I4P)
            if (.not. drawn(k)%contour_base) cycle
            ! through a copy: never an element of the list pushed onto it
            one = drawn(k)
            one%contour_base = .false.
            one%title = ''
            call push(drawn, one)
         enddo
      endif
   enddo
   call move_alloc(drawn, self%series)
   endsubroutine view3d_contours


   subroutine contour_label_series(self, s, drawn)
   !< The labels of the contour levels of the surface `s` (a function `with labels`), gnuplot's cntr3d_labels: on the base
   !< plane, at the points `start`, `start + interval`, ... of each contour line (`set cntrlabel start N interval M`),
   !< each the level's text (`set cntrlabel format`, leading blanks off), centred, boxed with the item; no key entry.
   !< Counted first, then filled (nvfortran 26.9: no character array grown by assignment, bug 31).
   class(axes_state),               intent(in)    :: self     !< Panel.
   integer(I4P),                     intent(in)    :: s        !< Surface series.
   type(series_object), allocatable, intent(inout) :: drawn(:) !< Series as drawn.
   type(series_object)                             :: marks    !< The labels.
   real(R8P), allocatable                          :: cx(:), cy(:), cz(:) !< Lines, NaN separated.
   real(R8P), allocatable                          :: level(:) !< Level of each chunk.
   logical,   allocatable                          :: first(:) !< First chunk of its level.
   integer(I4P)                                    :: n        !< Labels.
   integer(I4P)                                    :: pass     !< 1 count, 2 fill.
   integer(I4P)                                    :: c        !< Chunk counter.
   integer(I4P)                                    :: r        !< Row.
   integer(I4P)                                    :: i        !< Point within the chunk.
   integer(I4P)                                    :: d        !< Dataset.
   integer(I4P)                                    :: every    !< Interval (999 for none, as gnuplot).

   every = self%contour%label_interval
   if (every <= 0_I4P) every = 999_I4P
   do pass = 1_I4P, 2_I4P
      if (pass == 2_I4P) then
         if (n == 0_I4P) return
         allocate(marks%x(n), marks%y(n), marks%z(n), marks%texts(n))
      endif
      n = 0_I4P
      do d = minval(self%series(s)%scan_sets(1:self%series(s)%grid_scans)), &
             maxval(self%series(s)%scan_sets(1:self%series(s)%grid_scans))
         call surface_contours(self, self%series(s), d, cx, cy, cz, level, first)
         if (size(level) == 0) cycle
         r = 0_I4P
         do c = 1_I4P, size(level, kind=I4P)
            i = 0_I4P
            do
               r = r + 1_I4P
               if (r > size(cx, kind=I4P)) exit
               if (.not. ieee_is_finite(cx(r))) exit
               if (mod(i - self%contour%label_start, every) == 0_I4P) then
                  n = n + 1_I4P
                  if (pass == 2_I4P) then
                     marks%x(n) = cx(r)
                     marks%y(n) = cy(r)
                     marks%z(n) = cz(r)
                     marks%texts(n) = trim(adjustl(contour_label(self%contour%format, level(c))))
                  endif
               endif
               i = i + 1_I4P
            enddo
         enddo
      enddo
   enddo
   marks%style = self%series(s)%style
   marks%style%with = WITH_LABELS
   marks%text_anchor = 'middle'
   marks%text_boxed = self%series(s)%text_boxed
   marks%title = ''
   marks%contour = .true.
   marks%contour_base = .true.
   call push(drawn, marks)
   endsubroutine contour_label_series


   subroutine contour_series(self, s, drawn, heights)
   !< The contour lines of the surface `s` as lines, gnuplot's: a series per level in linetypes after the surface's (or
   !< from `firstlinetype`), its width times the surface's, titled by the level's label (`set cntrlabel format`), the
   !< levels in gnuplot's order; `onecolor`: one series in the surface's color, no key entry. With `heights` (a 3D
   !< view) each keeps the heights of its lines.
   class(axes_state),               intent(in)    :: self     !< Panel.
   integer(I4P),                     intent(in)    :: s        !< Surface series.
   type(series_object), allocatable, intent(inout) :: drawn(:) !< Series as drawn.
   logical, optional,                intent(in)    :: heights  !< The heights kept.
   type(series_object)                             :: lines    !< A level.
   real(R8P), allocatable                          :: cx(:), cy(:), cz(:) !< Lines, NaN separated.
   real(R8P), allocatable                          :: level(:) !< Level of each chunk.
   logical,   allocatable                          :: first(:) !< First chunk of its level.
   integer(I4P)                                    :: c        !< Chunk counter.
   integer(I4P)                                    :: r        !< Row of the lines.
   integer(I4P)                                    :: r0       !< First row of the level.
   integer(I4P)                                    :: ic       !< Level counter.
   integer(I4P)                                    :: lt       !< Linetype of the level.

   integer(I4P)                                    :: d        !< Dataset.

   do d = minval(self%series(s)%scan_sets(1:self%series(s)%grid_scans)), &
          maxval(self%series(s)%scan_sets(1:self%series(s)%grid_scans))
   call surface_contours(self, self%series(s), d, cx, cy, cz, level, first)
   if (size(level) == 0) cycle
   r = 0_I4P
   r0 = 1_I4P
   ic = 0_I4P
   do c = 1_I4P, size(level, kind=I4P)
      ! the rows of the chunk and its NaN row
      do
         r = r + 1_I4P
         if (r >= size(cx, kind=I4P)) exit
         if (.not. ieee_is_finite(cx(r))) exit
      enddo
      if (c < size(level, kind=I4P)) then
         if (.not. first(c + 1_I4P) .or. self%contour%onecolor) cycle
      endif
      ! a level (or, onecolor, all of them) complete: its series
      ic = ic + 1_I4P
      lines%x = cx(r0:r)
      lines%y = cy(r0:r)
      if (present(heights)) then
         if (heights) then
            lines%z = cz(r0:r)
            lines%contour = .true.
         endif
      endif
      lines%style = self%series(s)%style
      lines%style%with = WITH_LINES
      ! the contours of a pm3d item are not stroked, their key entries a text alone (gnuplot 6.0's svg)
      lines%key_blank = self%series(s)%style%with == WITH_PM3D
      if (lines%key_blank) then
         lines%x = [real(R8P) :: ]
         lines%y = [real(R8P) :: ]
      endif
      lines%x2 = self%series(s)%x2
      lines%y2 = self%series(s)%y2
      lt = 0_I4P
      if (self%contour%onecolor) then
         lines%title = ''
      elseif (len(self%series(s)%title) == 0) then
         ! an untitled surface (`notitle`): its levels have no key entries either (gnuplot's title_is_suppressed)
         ! the levels from the surface's own linetype (a linetype reserved later, hidden3d's underside, not counted)
         lt = s + self%color_shift + ic
         if (self%series(s)%linetype > 0_I4P) lt = self%series(s)%linetype + ic
         if (self%contour%firstlinetype > 0_I4P) lt = self%contour%firstlinetype + ic - 1_I4P
         lines%style%color = default_color(lt, self%linecolors)
         call level_dash(lt)
         lines%title = ''
      else
         ! the levels from the surface's own linetype (a linetype reserved later, hidden3d's underside, not counted)
         lt = s + self%color_shift + ic
         if (self%series(s)%linetype > 0_I4P) lt = self%series(s)%linetype + ic
         if (self%contour%firstlinetype > 0_I4P) lt = self%contour%firstlinetype + ic - 1_I4P
         lines%style%color = default_color(lt, self%linecolors)
         call level_dash(lt)
         lines%title = contour_label(self%contour%format, level(c))
         lines%title_plain = .true.
      endif
      call push(drawn, lines)
      r0 = r + 1_I4P
   enddo
   enddo
   contains
      subroutine level_dash(k)
      !< The dash type and width of linetype `k` (`set linetype k lw W dt D`) on the level's lines, the width times the
      !< surface's, as gnuplot's contour lines (probed: `lw 0.5` on an `lw 2` surface draws 1.0, its dots 1.0,2.5).
      integer(I4P), intent(in) :: k !< Linetype.

      if (k >= 1_I4P .and. k <= MAX_LINETYPES) then
         if (self%lt_dt(k) > 0_I4P) lines%style%dashtype = self%lt_dt(k)
         if (self%lt_lw(k) >= 0.0_R8P) lines%style%linewidth = lines%style%linewidth * self%lt_lw(k)
      endif
      endsubroutine level_dash
   endsubroutine contour_series


   subroutine surface_contours(self, series, dataset, cx, cy, cz, level, first)
   !< The contour lines of the surface of a 3D `series` from its `dataset` (foresight_contour): its grid scans in
   !< gnuplot's order (the data's last first), as many points per row as its first, the points in the fixed x, y and z
   !< ranges, the heights' extent over the defined ones.
   class(axes_state),     intent(in)  :: self     !< Panel.
   type(series_object),    intent(in)  :: series   !< Surface.
   integer(I4P),           intent(in)  :: dataset  !< Its dataset.
   real(R8P), allocatable, intent(out) :: cx(:), cy(:), cz(:) !< Lines, NaN separated.
   real(R8P), allocatable, intent(out) :: level(:) !< Level of each chunk.
   logical,   allocatable, intent(out) :: first(:) !< First chunk of its level.
   real(R8P), allocatable              :: gx(:,:), gy(:,:), gz(:,:) !< Grid.
   logical,   allocatable              :: gin(:,:), gdef(:,:) !< In range, defined.
   integer(I4P), allocatable           :: rows(:)  !< Scans of the dataset, in gnuplot's order.
   integer(I4P)                        :: nx, ny   !< Grid size.
   integer(I4P)                        :: i, j, q, k !< Counters.

   rows = pack([(merge(series%grid_scans + 1_I4P - j, j, series%data_scans), j = 1_I4P, series%grid_scans)], &
               [(series%scan_sets(merge(series%grid_scans + 1_I4P - j, j, series%data_scans)) == dataset, &
                 j = 1_I4P, series%grid_scans)])
   ny = size(rows, kind=I4P)
   allocate(cx(0), cy(0), cz(0), level(0), first(0))
   if (ny < 2_I4P) return
   deallocate(cx, cy, cz, level, first)
   nx = series%scans(2, rows(1)) - series%scans(1, rows(1)) + 1_I4P
   allocate(gx(nx, ny), gy(nx, ny), gz(nx, ny), gin(nx, ny), gdef(nx, ny))
   gx = 0.0_R8P
   gy = 0.0_R8P
   gz = 0.0_R8P
   gin = .false.
   gdef = .false.
   do j = 1_I4P, ny
      q = rows(j)
      do i = 1_I4P, nx
         k = series%scans(1, q) + i - 1_I4P
         if (k > series%scans(2, q)) cycle
         gx(i, j) = series%x(k)
         gy(i, j) = series%y(k)
         gz(i, j) = series%z(k)
         gdef(i, j) = ieee_is_finite(series%x(k)) .and. ieee_is_finite(series%y(k)) .and. ieee_is_finite(series%z(k))
         gin(i, j) = gdef(i, j)
         if (gin(i, j)) gin(i, j) = inside(self%xaxis, gx(i, j)) .and. inside(self%yaxis, gy(i, j)) .and. &
                                    inside(self%zaxis, gz(i, j))
      enddo
   enddo
   call contour_lines(gx, gy, gz, gin, gdef, self%contour, self%zaxis%log, cx, cy, cz, level, first)
   contains
      pure function inside(axis, v) result(yes)
      !< Whether `v` lies within the fixed ends of `axis`.
      type(axis_object), intent(in) :: axis !< Axis.
      real(R8P),         intent(in) :: v    !< Value.
      logical                       :: yes  !< Inside.

      yes = .true.
      if (axis%min_fixed .and. axis%max_fixed) then
         yes = v >= min(axis%min_user, axis%max_user) .and. v <= max(axis%min_user, axis%max_user)
      elseif (axis%min_fixed) then
         yes = v >= axis%min_user
      elseif (axis%max_fixed) then
         yes = v <= axis%max_user
      endif
      endfunction inside
   endsubroutine surface_contours


   pure function contour_label(format, z) result(label)
   !< A level's label in the `set cntrlabel` format (gnuplot's gprintf, "%8.3g" by default), its blanks kept.
   character(len=*), intent(in)  :: format !< Format.
   real(R8P),        intent(in)  :: z      !< Level.
   character(len=:), allocatable :: label  !< Label.
   character(len=:), allocatable :: sup    !< Exponent of %h formats.
   integer(I8P)                  :: mantissa !< Decimal mantissa.
   integer(I4P)                  :: e      !< Decimal exponent.

   call decimal_of(z, mantissa, e)
   call format_value(trim(format), mantissa, e, 10.0_R8P, label, sup)
   if (len(sup) > 0) label = label//'^{'//sup//'}'
   endfunction contour_label


   subroutine pm3d_series(series, settings, xaxis, yaxis, zaxis, titled, mx, my, quads, lows, highs, mids, zrange, &
                          slice_colors)
   !< The pm3d quadrangles of a 3D `series` as a series of polygons (see map_surfaces); `titled` keeps its key entry
   !< (a `with pm3d` item; the quadrangles of an implicit pm3d have none); a `mask` item keeps the quadrangles whose
   !< first corner lies in a mask polygon (`mx`, `my`), as gnuplot's pm3d_plot. A quadrangle needs a corner within the
   !< x, y and z ranges set; at the surface alone (`at s`, no base nor top) gnuplot's `clip z` clips it to the z range
   !< set (clip_filled_polygon), its color that of the whole quadrangle; the color axis autoscales over the points
   !< within the ranges (the two lone points), not over the quadrangles' values.
   type(series_object), intent(in)  :: series   !< Surface.
   type(pm3d_object),   intent(in)  :: settings !< pm3d settings.
   type(axis_object),   intent(in)  :: xaxis    !< Horizontal axis.
   type(axis_object),   intent(in)  :: yaxis    !< Vertical axis.
   type(axis_object),   intent(in)  :: zaxis    !< Height axis.
   logical,             intent(in)  :: titled   !< Keep the title.
   real(R8P),           intent(in)  :: mx(:)    !< Mask polygons abscissae, NaN separated.
   real(R8P),           intent(in)  :: my(:)    !< Mask polygons ordinates.
   type(series_object), intent(out) :: quads    !< Quadrangles.
   real(R8P),         optional, intent(in) :: lows(:)  !< `with contourfill`: slice lows.
   real(R8P),         optional, intent(in) :: highs(:) !< Slice highs.
   real(R8P),         optional, intent(in) :: mids(:)  !< Slice color values.
   real(R8P),         optional, intent(in) :: zrange(2) !< z axis range.
   character(len=24), optional, intent(in) :: slice_colors(:) !< Slice colors (`firstlinetype`), else the palette's.
   real(R8P), allocatable           :: c(:)     !< Color values of the points.
   real(R8P), allocatable           :: pz(:)    !< Polygon heights.
   real(R8P), allocatable           :: cx(:), cy(:), cz(:) !< Polygons of the slices.
   integer(I4P), allocatable        :: sl(:), src(:) !< Their slices and quadrangles.
   real(R8P), allocatable           :: px(:)    !< Polygon abscissae.
   real(R8P), allocatable           :: py(:)    !< Polygon ordinates.
   real(R8P), allocatable           :: pc(:)    !< Polygon color values.
   logical, allocatable             :: inrange(:) !< Points within the fixed x and y ranges.
   logical, allocatable             :: keep(:)  !< Polygon rows kept (mask).
   real(R8P)                        :: nan      !< NaN.
   real(R8P)                        :: crange(2) !< Color range of the lone points.
   logical                          :: zfixed   !< The z range set at both ends.
   integer(I4P)                     :: k        !< A defined point.

   nan = ieee_value(1.0_R8P, ieee_quiet_nan)
   c = series%z
   if (allocated(series%zvalues)) then
      if (size(series%zvalues) == size(series%z)) c = series%zvalues
   endif
   inrange = ieee_is_finite(series%x) .and. ieee_is_finite(series%y)
   zfixed = zaxis%min_fixed .and. zaxis%max_fixed
   ! within the x, y and z ranges set (both ends), as gnuplot's INRANGE points; element-wise, never comparing a NaN
   do k = 1_I4P, size(inrange, kind=I4P)
      if (.not. inrange(k)) cycle
      if (xaxis%min_fixed .and. xaxis%max_fixed) inrange(k) = series%x(k) >= min(xaxis%min_user, xaxis%max_user) .and. &
                                                          series%x(k) <= max(xaxis%min_user, xaxis%max_user)
      if (.not. inrange(k)) cycle
      if (yaxis%min_fixed .and. yaxis%max_fixed) inrange(k) = series%y(k) >= min(yaxis%min_user, yaxis%max_user) .and. &
                                                          series%y(k) <= max(yaxis%min_user, yaxis%max_user)
      if (.not. inrange(k)) cycle
      if (zfixed) inrange(k) = series%z(k) >= min(zaxis%min_user, zaxis%max_user) .and. &
                               series%z(k) <= max(zaxis%min_user, zaxis%max_user)
   enddo
   call pm3d_polygons(series%x, series%y, series%z, c, series%scans, series%scan_sets, series%grid_scans, settings, &
                      inrange, px, py, pc, rgb=series%zvalues_rgb, pz=pz)
   if (series%masked) then
      ! the quadrangles (4 corners and a NaN row each) of a masked first corner dropped
      allocate(keep(size(px)))
      keep = .true.
      do k = 1_I4P, size(px, kind=I4P) - 4_I4P, 5_I4P
         if (masked(px(k), py(k), mx, my)) keep(k:k + 4_I4P) = .false.
      enddo
      px = pack(px, keep)
      py = pack(py, keep)
      pc = pack(pc, keep)
      pz = pack(pz, keep)
   endif
   ! `with contourfill`: the quadrangles clipped to each slice in turn, each row the value of its slice's color
   if (present(lows)) then
      call contourfill_polygons(px, py, pz, lows, highs, zrange, cx, cy, cz, sl, src)
      px = cx
      py = cy
      deallocate(pc)
      allocate(pc(size(cx)))
      do k = 1_I4P, size(cx, kind=I4P)
         pc(k) = nan
         if (sl(k) > 0_I4P) pc(k) = mids(sl(k))
      enddo
   elseif (settings%clip_z .and. zfixed .and. scan(settings%at, 'bt') == 0) then
      ! gnuplot's `clip z` at the surface: each quadrangle clipped to the z range, in its own color
      call contourfill_polygons(px, py, pz, [min(zaxis%min_user, zaxis%max_user)], &
                                [max(zaxis%min_user, zaxis%max_user)], [zaxis%min_user, zaxis%max_user], cx, cy, cz, &
                                sl, src)
      px = cx
      py = cy
      pz = cz
      deallocate(cz)
      allocate(cz(size(cx)))
      do k = 1_I4P, size(cx, kind=I4P)
         cz(k) = nan
         if (src(k) > 0_I4P) cz(k) = pc(src(k))
      enddo
      call move_alloc(cz, pc)
   endif
   ! `set pm3d depthorder`: the map seen from below (gnuplot's rot_x 180), the highest polygons drawn first
   if (settings%direction == 3_I4P .and. .not. present(lows)) call map_depth_order(px, py, pc, pz)
   quads%style = series%style
   quads%style%with = WITH_POLYGONS
   quads%style%fill = FILL_SOLID
   quads%style%density = 1.0_R8P
   quads%style%border = settings%border
   if (settings%border) then
      ! `set pm3d border`: each quadrangle outlined after its fill (gnuplot's), in its fill color with `retrace`
      quads%style%border_color = trim(settings%border_color)
      quads%style%linewidth = settings%border_lw
   endif
   quads%crisp = .true.
   quads%key_blank = .true.
   quads%title = ''
   if (titled .and. allocated(series%title)) quads%title = series%title
   quads%title_plain = series%title_plain
   quads%x2 = series%x2
   quads%y2 = series%y2
   ! two lone points of the surface's color range at a defined point (one row each: no polygon)
   ! a loop: nvfortran 26.9 refuses findloc on a logical array
   do k = 1_I4P, size(c, kind=I4P)
      if (ieee_is_finite(c(k)) .and. ieee_is_finite(series%x(k)) .and. ieee_is_finite(series%y(k))) exit
   enddo
   if (k <= size(c, kind=I4P)) then
      ! the color axis autoscaled over the points within the ranges set (gnuplot's store_and_update_range), all of them
      ! if none
      if (any(inrange .and. ieee_is_finite(c))) then
         crange = [minval(c, mask=inrange .and. ieee_is_finite(c)), maxval(c, mask=inrange .and. ieee_is_finite(c))]
      else
         crange = [minval(c, mask=ieee_is_finite(c)), maxval(c, mask=ieee_is_finite(c))]
      endif
      quads%cb_lone = .true.
      quads%x = [px, series%x(k), nan, series%x(k)]
      quads%y = [py, series%y(k), nan, series%y(k)]
      quads%zvalues = [pc, crange(1), nan, crange(2)]
   else
      quads%x = px
      quads%y = py
      quads%zvalues = pc
   endif
   ! `fc` the fill color, else the palette (gnuplot's lc palette of the quadrangles)
   quads%palette_mode = 1_I4P
   if (series%zvalues_rgb) then
      ! `lc rgb variable`: each quadrangle in its packed color; the color axis from the heights (gnuplot's autoscale),
      ! the palette painting only the two lone points
      allocate(quads%colors(size(quads%x)))
      quads%colors = ''
      do k = 1_I4P, size(pc, kind=I4P)
         quads%colors(k) = packed_hex(pc(k))
      enddo
      quads%colors_kept = .true.
      if (size(quads%zvalues) > size(pc)) then
         quads%zvalues(1:size(pc)) = nan
         quads%zvalues(size(pc) + 1:) = [minval(series%z, mask=ieee_is_finite(series%z)), nan, &
                                          maxval(series%z, mask=ieee_is_finite(series%z))]
      else
         quads%zvalues = nan
      endif
   endif
   if (allocated(series%style%fill_rgb)) then
      if (len(series%style%fill_rgb) > 0) then
         quads%palette_mode = 0_I4P
         deallocate(quads%zvalues)
      endif
   endif
   if (present(slice_colors)) then
      ! `set contourfill firstlinetype N`: each slice in its linetype color, the palette painting the lone points only
      if (allocated(quads%colors)) deallocate(quads%colors)
      allocate(quads%colors(size(quads%x)))
      quads%colors = ''
      do k = 1_I4P, size(sl, kind=I4P)
         if (sl(k) > 0_I4P) quads%colors(k) = slice_colors(sl(k))
      enddo
      quads%colors_kept = .true.
      if (allocated(quads%zvalues)) quads%zvalues(1:size(sl)) = nan
   endif
   endsubroutine pm3d_series


   pure subroutine map_depth_order(px, py, pc, pz)
   !< The polygons `px`, `py` (a NaN row after each), their color values `pc` and heights `pz`, reordered by their mean
   !< height, the highest first (a stable order): gnuplot's depth queue of a map view, seen from below.
   real(R8P), intent(inout) :: px(:) !< Abscissae.
   real(R8P), intent(inout) :: py(:) !< Ordinates.
   real(R8P), intent(inout) :: pc(:) !< Color values.
   real(R8P), intent(inout) :: pz(:) !< Heights.
   integer(I4P)             :: first(size(px) + 1) !< First row of each polygon.
   real(R8P)                :: key(size(px))       !< Mean height of each polygon.
   integer(I4P)             :: order(size(px))     !< Polygons in drawing order.
   real(R8P)                :: ox(size(px)), oy(size(px)), oc(size(px)), oz(size(px)) !< Reordered rows.
   integer(I4P)             :: n, r, k, m, i, j, t !< Counters.

   n = 0_I4P
   r = 1_I4P
   do while (r <= size(px, kind=I4P))
      if (.not. ieee_is_finite(px(r))) then
         r = r + 1_I4P
         cycle
      endif
      n = n + 1_I4P
      first(n) = r
      k = r
      do while (k <= size(px, kind=I4P))
         if (.not. ieee_is_finite(px(k))) exit
         k = k + 1_I4P
      enddo
      key(n) = sum(pz(r:k - 1_I4P)) / real(k - r, R8P)
      r = k + 1_I4P
   enddo
   if (n < 2_I4P) return
   first(n + 1_I4P) = size(px, kind=I4P) + 2_I4P
   order(1:n) = [(i, i = 1_I4P, n)]
   ! insertion sort, stable, the highest first
   do i = 2_I4P, n
      t = order(i)
      j = i - 1_I4P
      do while (j >= 1_I4P)
         if (key(order(j)) >= key(t)) exit
         order(j + 1_I4P) = order(j)
         j = j - 1_I4P
      enddo
      order(j + 1_I4P) = t
   enddo
   m = 0_I4P
   do i = 1_I4P, n
      r = first(order(i))
      k = r
      do while (k <= size(px, kind=I4P))
         if (.not. ieee_is_finite(px(k))) exit
         k = k + 1_I4P
      enddo
      ! the polygon and its NaN row
      ox(m + 1_I4P:m + k - r) = px(r:k - 1_I4P)
      oy(m + 1_I4P:m + k - r) = py(r:k - 1_I4P)
      oc(m + 1_I4P:m + k - r) = pc(r:k - 1_I4P)
      oz(m + 1_I4P:m + k - r) = pz(r:k - 1_I4P)
      m = m + k - r + 1_I4P
      if (m <= size(px, kind=I4P)) then
         ox(m) = px(min(k, size(px, kind=I4P)))
         oy(m) = py(min(k, size(px, kind=I4P)))
         oc(m) = pc(min(k, size(px, kind=I4P)))
         oz(m) = pz(min(k, size(px, kind=I4P)))
      endif
   enddo
   px(1:m) = ox(1:m)
   py(1:m) = oy(1:m)
   pc(1:m) = oc(1:m)
   pz(1:m) = oz(1:m)
   endsubroutine map_depth_order


   function map_geometry_of(self, x0, y0, width, height, font_size) result(geo)
   !< The geometry of the panel's map view in the box of top-left corner (`x0`, `y0`) and size `width` x `height`
   !< [px] (foresight_view3d's map_layout): gnuplot's title lines (one, plus the backslashes of its text, as gnuplot
   !< counts them), the color box at the right, the x2 and y2 labels, the margins, `set size ratio`.
   class(axes_state), intent(in) :: self      !< Panel.
   real(R8P),          intent(in) :: x0        !< Box left side [px].
   real(R8P),          intent(in) :: y0        !< Box top side [px].
   real(R8P),          intent(in) :: width     !< Box width [px].
   real(R8P),          intent(in) :: height    !< Box height [px].
   real(R8P),          intent(in) :: font_size !< Font size [px].
   type(map_geometry)             :: geo       !< Geometry.
   integer(I4P)                   :: lines     !< Title lines.
   integer(I4P)                   :: k         !< Character counter.
   real(R8P)                      :: box(4)    !< Panel box: left, top, width, height [px].

   lines = 0_I4P
   if (self%has_title()) lines = 1_I4P + count([(self%title(k:k) == '\', k = 1_I4P, len(self%title, kind=I4P))])
   ! gnuplot's panel box (a multiplot layout's: its title band apart), else the rendering one, as a 3D view's
   box = [x0, y0, width, height]
   if (self%box3d(1) >= 0.0_R8P) box = [self%box3d(1) * self%canvas(1), &
                                        (1.0_R8P - self%box3d(2) - self%box3d(4)) * self%canvas(2), &
                                        self%box3d(3) * self%canvas(1), self%box3d(4) * self%canvas(2)]
   geo = map_layout(self%view3d, box, self%canvas, font_size, lines, &
                    self%colorbox .and. self%has_image(palette=.true.) .and. .not. self%cbox%user, &
                    self%x2axis%has_label(), self%y2axis%has_label(), self%x2_active, &
                    merge(self%xaxis%tics%scale(1), 0.0_R8P, self%xaxis%tics%mirror .and. self%xaxis%tics%out), &
                    self%margin_user, self%margin_screen, self%ratio, self%xaxis%hi - self%xaxis%lo, &
                    self%yaxis%hi - self%yaxis%lo)
   endfunction map_geometry_of


   subroutine draw_map_frame(self, backend, geo, font_size)
   !< The frame of a map view, gnuplot 6.0's (graph3d.c, its `set view map` branches): the border; the x ticks inward
   !< from the bottom (mirrored from the top), their labels below, the y ticks inward from the left (mirrored from the
   !< right), their labels at the left, with the lengths and gaps of gnuplot's projection (`geo`); the x label a line
   !< and a half below the tick labels, the y label left of the widest of them; the title above the plot. Texts are
   !< centred on their anchors, as gnuplot's svg terminal.
   class(axes_state),    intent(in)    :: self      !< Panel.
   class(backend_object), intent(inout) :: backend   !< Output device.
   type(map_geometry),    intent(in)    :: geo       !< Geometry.
   real(R8P),             intent(in)    :: font_size !< Font size [px].
   real(R8P)                            :: p         !< Tick position [px].
   real(R8P)                            :: length    !< Tick length [px], negative outward.
   real(R8P)                            :: out_x     !< Room of the outward x ticks below the border [px].
   real(R8P)                            :: out_y     !< Room of the outward y ticks left of the border [px].
   integer(I4P)                         :: widest    !< Widest y tick label [characters].
   integer(I4P)                         :: t         !< Tick counter.
   character(len=:), allocatable        :: bcolor    !< Border color.
   type(style_object)                   :: bline     !< Border line.

   associate(left => geo%area(1), right => geo%area(2), top => geo%area(3), bottom => geo%area(4))
      bcolor = FRAME_COLOR
      if (allocated(self%border_lc)) bcolor = self%border_lc
      bline%dashtype = self%border_dt
      bline%linewidth = self%border_lw
      if (iand(self%border, 15_I4P) == 15_I4P .and. self%border_dt == 1_I4P) then
         call backend%rect(left, top, right - left, bottom - top, bcolor, 'none', self%border_lw)
      else
         if (btest(self%border, 0)) call backend%polyline([left, right], [bottom, bottom], bcolor, self%border_lw, &
                                                          bline%dasharray(self%dashes))
         if (btest(self%border, 1)) call backend%polyline([left, left], [bottom, top], bcolor, self%border_lw, &
                                                          bline%dasharray(self%dashes))
         if (btest(self%border, 2)) call backend%polyline([left, right], [top, top], bcolor, self%border_lw, &
                                                          bline%dasharray(self%dashes))
         if (btest(self%border, 3)) call backend%polyline([right, right], [bottom, top], bcolor, self%border_lw, &
                                                          bline%dasharray(self%dashes))
      endif
      out_x = merge(geo%xtic * self%xaxis%tics%scale(1), 0.0_R8P, self%xaxis%tics%out)
      out_y = merge(geo%ytic * self%yaxis%tics%scale(1), 0.0_R8P, self%yaxis%tics%out)
      call backend%begin_group('fs-xticks')
      do t = 1_I4P, size(self%xaxis%ticks, kind=I4P)
         if (.not. within(self%xaxis, self%xaxis%ticks(t)%value)) cycle
         p = left + self%xaxis%to_unit(self%xaxis%ticks(t)%value) * (right - left)
         length = geo%xtic * merge(self%xaxis%tics%scale(1), self%xaxis%tics%scale(2), self%xaxis%ticks(t)%major)
         if (self%xaxis%tics%out) length = -length
         call backend%polyline([p, p], [bottom, bottom - length], FRAME_COLOR, 1.0_R8P, '')
         if (self%xaxis%tics%mirror) call backend%polyline([p, p], [top, top + length], FRAME_COLOR, 1.0_R8P, '')
         if (.not. self%xaxis%ticks(t)%major) cycle
         backend%font = self%xaxis%tics%font
         call lines_text(backend, p + label_dx(self%xaxis%tics, font_size), bottom + geo%xdrop + out_x + geo%shift + &
                         label_dy(self%xaxis%tics, font_size), self%xaxis%ticks(t)%label, self%xaxis%ticks(t)%sup, &
                         geo%vchar, self%xaxis%tics%color)
         backend%font = font_object()
      enddo
      call backend%end_group
      call backend%begin_group('fs-yticks')
      widest = 0_I4P
      do t = 1_I4P, size(self%yaxis%ticks, kind=I4P)
         if (.not. within(self%yaxis, self%yaxis%ticks(t)%value)) cycle
         p = bottom - self%yaxis%to_unit(self%yaxis%ticks(t)%value) * (bottom - top)
         length = geo%ytic * merge(self%yaxis%tics%scale(1), self%yaxis%tics%scale(2), self%yaxis%ticks(t)%major)
         if (self%yaxis%tics%out) length = -length
         call backend%polyline([left, left + length], [p, p], FRAME_COLOR, 1.0_R8P, '')
         if (self%yaxis%tics%mirror) call backend%polyline([right, right - length], [p, p], FRAME_COLOR, 1.0_R8P, '')
         if (.not. self%yaxis%ticks(t)%major) cycle
         ! gnuplot's widest label in characters, the blank of its default format ("% h") counted
         widest = max(widest, len_trim(self%yaxis%ticks(t)%label, kind=I4P) + &
                              merge(1_I4P, 0_I4P, .not. self%yaxis%tics%has_format() .and. &
                                                  index(self%yaxis%ticks(t)%label, '-') /= 1))
         call tick_label(backend, self%yaxis%tics, font_size, left - geo%ygap - out_y, p + geo%shift, &
                         self%yaxis%ticks(t)%label, 'end', self%yaxis%ticks(t)%sup, 0.0_R8P)
      enddo
      call backend%end_group
      if (self%xaxis%has_label()) then
         backend%literal = self%label_plain(1)
         call map_text(0.5_R8P * (left + right), bottom + geo%xdrop + out_x + 1.5_R8P * geo%vchar + geo%shift, &
                       self%xaxis%label, 1_I4P, 0.0_R8P)
      endif
      if (self%yaxis%has_label()) then
         backend%literal = self%label_plain(2)
         call map_text(left - geo%ygap - out_y - (0.5_R8P + real(widest, R8P)) * geo%hchar + geo%shift, &
                       0.5_R8P * (top + bottom), self%yaxis%label, 2_I4P, -90.0_R8P)
      endif
      backend%literal = .false.
      if (self%has_title()) then
         backend%literal = self%title_plain
         backend%boxed = self%title_boxed
         backend%font = self%title_font
         block
            real(R8P) :: d(2) !< Title shift [px, y down].

            d = offset_px(self%title_offset, self%title_offset_system, [right - left, bottom - top], self%canvas, &
                          font_size)
            call text_rows(backend, 0.5_R8P * (left + right) + d(1), geo%title_y + geo%shift + d(2), self%title, &
                           trim(self%title_anchor), geo%vchar, trim(self%title_color))
         endblock
         backend%literal = .false.
         backend%boxed = .false.
         backend%font = font_object()
      endif
   endassociate
   contains
      subroutine map_text(x, y, string, k, angle)
      !< Axis label `k` (1 x, 2 y) at (`x`, `y`) [px], rotated by `angle` (0 for none), shifted by its `offset`
      !< [characters, y up], in its color and font.
      real(R8P),        intent(in) :: x      !< Abscissa [px].
      real(R8P),        intent(in) :: y      !< Ordinate [px].
      character(len=*), intent(in) :: string !< Label.
      integer(I4P),     intent(in) :: k      !< Label: 1 x, 2 y.
      real(R8P),        intent(in) :: angle  !< Rotation [degrees], 0 for none.
      real(R8P)                    :: px     !< Shifted abscissa [px].
      real(R8P)                    :: py     !< Shifted ordinate [px].

      px = x + self%label_offset(1, k) * geo%hchar
      py = y - self%label_offset(2, k) * geo%vchar
      backend%boxed = btest(self%label_boxed, k - 1_I4P)
      backend%font = self%label_font(k)
      if (len_trim(self%label_color(k)) > 0) then
         if (angle /= 0.0_R8P) then
            call backend%text(px, py, string, 'middle', rotate=angle, color=trim(self%label_color(k)))
         else
            call backend%text(px, py, string, 'middle', color=trim(self%label_color(k)))
         endif
      elseif (angle /= 0.0_R8P) then
         call backend%text(px, py, string, 'middle', rotate=angle)
      else
         call backend%text(px, py, string, 'middle')
      endif
      backend%boxed = .false.
      backend%font = font_object()
      endsubroutine map_text
   endsubroutine draw_map_frame


   subroutine draw_view3d_frame(self, backend, f, front, font_size, raw)
   !< The box of a 3D view, gnuplot 6.0's draw_3d_graphbox in its two passes (`front`: the front part, else the back):
   !< the base edges (border bits 1 to 8: front left, back left, front right, back right), the verticals (16 to 128:
   !< the z axis corner, back, right, front; unset ones from the base to the surface corners), the top edges (256 to
   !< 2048); the x and y ticks along the front (or back) base edges with their labels, the z ticks at the z axis
   !< corner, the grid on the base and the zero axes (back pass); the x, y and z labels (front pass).
   class(axes_state),    intent(in)    :: self      !< Panel.
   class(backend_object), intent(inout) :: backend   !< Output device.
   type(view3d_frame),    intent(in)    :: f         !< The view.
   logical,               intent(in)    :: front     !< The front pass, else the back one.
   real(R8P),             intent(in)    :: font_size !< Font size [px].
   type(series_object),   intent(in)    :: raw(:)    !< Series as given (their corner heights).
   character(len=:), allocatable        :: bcolor    !< Border color.
   character(len=:), allocatable        :: gcolor    !< Grid color.
   character(len=:), allocatable        :: bdash     !< Border dashes.
   character(len=:), allocatable        :: zero_dashes !< Zero axes dashes.
   type(style_object)                   :: bline     !< Border line.
   real(R8P)                            :: base(3, 4)  !< Base corners in the view: z axis corner, back, right, front.
   real(R8P)                            :: bottom(3, 4) !< Floor corners.
   real(R8P)                            :: top(3, 4)   !< Ceiling corners.
   real(R8P)                            :: corners(2, 4) !< Corner x, y (axis values).
   real(R8P)                            :: heights(2, 2) !< Surface heights at the xy corners (linear z).
   real(R8P)                            :: depths(2, 2)  !< Surface depths at the xy corners.
   real(R8P)                            :: v0(3), v1(3), v2(3), v3(3) !< View points.
   real(R8P)                            :: unit(3)   !< Unit tick direction (gnuplot's tic_unitx..z).
   real(R8P)                            :: p(2)      !< Page position [px].
   real(R8P)                            :: mid       !< Middle of an axis (axis value).
   real(R8P)                            :: other     !< Other end of the base (axis value).
   real(R8P)                            :: place     !< Tick value.
   real(R8P)                            :: sc        !< Tick scale, negative outward.
   real(R8P)                            :: zlo, zhi  !< z axis ends (linear).
   character(len=6)                     :: anchor    !< Text anchor.
   logical                              :: surface   !< The surfaces drawn (the rest of the box with them).
   logical                              :: ticks     !< This pass draws the ticks.
   logical                              :: labels    !< This pass draws the x and y labels.
   logical                              :: xzp       !< `set view projection xz` (gnuplot's xz_projection).
   logical                              :: yzp       !< `set view projection yz`.
   logical                              :: zxp       !< Seen along y without a projection (rot_x 90 or 270, rot_z 0).
   real(R8P)                            :: angle     !< Label rotation [deg, counterclockwise].
   integer(I4P)                         :: c         !< Corner counter.
   integer(I4P)                         :: t         !< Tick counter.

   bcolor = FRAME_COLOR
   if (allocated(self%border_lc)) bcolor = self%border_lc
   bline%dashtype = self%border_dt
   bline%linewidth = self%border_lw
   bdash = bline%dasharray(self%dashes)
   bline%dashtype = self%zero_dt
   zero_dashes = bline%dasharray(self%dashes)
   gcolor = GRID_COLOR
   if (allocated(self%grid_lc)) gcolor = self%grid_lc
   surface = self%view3d%surface
   xzp = self%view3d%projection == 1_I4P
   yzp = self%view3d%projection == 2_I4P
   zxp = self%view3d%projection == 0_I4P .and. self%view3d%rot_z == 0.0_R8P .and. &
         (self%view3d%rot_x == 90.0_R8P .or. self%view3d%rot_x == 270.0_R8P)
   ticks = (self%view3d%rot_x <= 90.0_R8P .neqv. front)
   labels = .not. ticks
   zlo = view3d_lin(self%zaxis%lo, self%zaxis%log)
   zhi = view3d_lin(self%zaxis%hi, self%zaxis%log)
   corners(:, 1) = f%zaxis_xy
   corners(:, 2) = f%back_xy
   corners(:, 3) = f%right_xy
   corners(:, 4) = f%front_xy
   do c = 1_I4P, 4_I4P
      base(:, c) = view3d_xyz(f, corners(1, c), corners(2, c), f%base_z, base=.true.)
      bottom(:, c) = view3d_xyz(f, corners(1, c), corners(2, c), f%floor_z, base=.true.)
      top(:, c) = view3d_xyz(f, corners(1, c), corners(2, c), f%ceiling_z, base=.true.)
   enddo
   call backend%begin_group('fs-border')
   if (self%border /= 0_I4P .and. (xzp .or. yzp .or. zxp)) then
      ! a plane seen edge-on: its rectangle (gnuplot's draw_3d_graphbox, the border's front layer), the border bits 1
      ! to 4 its sides from the bottom left corner
      if (front) call plane_border
   elseif (self%border /= 0_I4P) then
      if (front) then
         if (btest(self%border, 2)) call line3(base(:, 3), base(:, 4), bcolor, self%border_lw, bdash)
         if (btest(self%border, 0)) call line3(base(:, 1), base(:, 4), bcolor, self%border_lw, bdash)
      else
         if (btest(self%border, 1)) call line3(base(:, 1), base(:, 2), bcolor, self%border_lw, bdash)
         if (btest(self%border, 3)) call line3(base(:, 3), base(:, 2), bcolor, self%border_lw, bdash)
      endif
      if (surface) then
         if (iand(self%border, 240_I4P) == 240_I4P) then
            if (front) then
               call line3(bottom(:, 4), top(:, 4), bcolor, self%border_lw, bdash)
            else
               call line3(bottom(:, 1), top(:, 1), bcolor, self%border_lw, bdash)
               call line3(bottom(:, 2), top(:, 2), bcolor, self%border_lw, bdash)
               call line3(bottom(:, 3), top(:, 3), bcolor, self%border_lw, bdash)
            endif
         else
            call corner_heights(raw, f, self%xaxis, self%yaxis, heights, depths)
            ! unset cornerpoles: no vertical from the base plane to the surface
            if (.not. self%view3d%cornerpoles) depths = heights
            if (front) then
               call vertical(4_I4P, 7_I4P)
            else
               call vertical(1_I4P, 4_I4P)
               call vertical(2_I4P, 5_I4P)
               call vertical(3_I4P, 6_I4P)
            endif
         endif
         if (front) then
            if (btest(self%border, 10)) call line3(top(:, 1), top(:, 4), bcolor, self%border_lw, bdash)
            if (btest(self%border, 11)) call line3(top(:, 3), top(:, 4), bcolor, self%border_lw, bdash)
         else
            if (btest(self%border, 8)) call line3(top(:, 1), top(:, 2), bcolor, self%border_lw, bdash)
            if (btest(self%border, 9)) call line3(top(:, 3), top(:, 2), bcolor, self%border_lw, bdash)
         endif
      endif
   endif
   call backend%end_group
   ! the x axis: ticks along the base edge at xaxis_y, inward toward the other edge
   if ((self%xaxis%tics%mode /= TICS_NONE .or. self%xaxis%has_label()) .and. .not. f%yz_plane) then
      mid = axis_middle(self%xaxis)
      other = self%yaxis%lo + self%yaxis%hi - f%xaxis_y
      v0 = view3d_xyz(f, mid, f%xaxis_y, f%base_z, base=.true.)
      v1 = view3d_xyz(f, mid, other, f%base_z, base=.true.)
      if (f%xz_plane) v1 = view3d_xyz(f, mid, f%xaxis_y, f%z(1) + f%z(2) - f%base_z, base=.true.)
      unit = (v1 - v0) / f%xyscaler
      if (ticks .and. self%xaxis%tics%mode /= TICS_NONE) then
         call backend%begin_group('fs-xticks')
         do t = 1_I4P, size(self%xaxis%ticks, kind=I4P)
            place = self%xaxis%ticks(t)%value
            if (.not. in_range(self%xaxis, place)) cycle
            v1 = view3d_xyz(f, place, f%xaxis_y, f%base_z, base=.true.)
            if (self%grid .and. self%grid_lines(merge(1_I4P, 5_I4P, self%xaxis%ticks(t)%major))) then
               v3 = view3d_xyz(f, place, other, f%base_z, base=.true.)
               call line3(v1, v3, gcolor, self%grid_lw, self%grid_dash_array())
            endif
            if (self%grid .and. self%view3d%grid_vertical .and. &
                self%grid_lines(merge(1_I4P, 5_I4P, self%xaxis%ticks(t)%major))) then
               if (self%view3d%rot_x > 90.0_R8P .and. self%view3d%rot_x < 270.0_R8P) then
                  v2 = view3d_xyz(f, place, f%xaxis_y, zlo, base=.true.)
                  v3 = view3d_xyz(f, place, f%xaxis_y, f%ceiling_z, base=.true.)
               else
                  v2 = view3d_xyz(f, place, other, zlo, base=.true.)
                  v3 = view3d_xyz(f, place, other, f%ceiling_z, base=.true.)
               endif
               call line3(v2, v3, gcolor, self%grid_lw, self%grid_dash_array())
            endif
            if (self%xaxis%tics%on_axis .and. .not. self%yaxis%log .and. in_range(self%yaxis, 0.0_R8P)) &
               v1 = view3d_xyz(f, place, 0.0_R8P, f%base_z, base=.true.)
            sc = merge(self%xaxis%tics%scale(1), self%xaxis%tics%scale(2), self%xaxis%ticks(t)%major)
            if (self%xaxis%tics%out) sc = -sc
            call line3(v1, v1 + unit * sc * f%vtic, FRAME_COLOR, 1.0_R8P, '')
            if (self%xaxis%tics%mirror) then
               v3 = view3d_xyz(f, place, other, f%base_z, base=.true.)
               if (xzp .or. zxp) v3 = view3d_xyz(f, place, f%xaxis_y, f%z(2), base=.true.)
               call line3(v3, v3 - unit * sc * f%vtic, FRAME_COLOR, 1.0_R8P, '')
            endif
            if (.not. self%xaxis%ticks(t)%major) cycle
            if (unit(1) * f%xscaler < -0.9_R8P) then
               anchor = 'start'
            elseif (unit(1) * f%xscaler < 0.9_R8P) then
               anchor = 'middle'
            else
               anchor = 'end'
            endif
            v2 = v1
            v2(1) = v1(1) - unit(1) * f%hchar
            v2(2) = v1(2) - unit(2) * f%vchar
            if (self%xaxis%tics%out) v2(1:2) = v2(1:2) - unit(1:2) * f%vtic * self%xaxis%tics%scale(1)
            p = view3d_page(f, v2, truncate=.true.)
            call tick_label(backend, self%xaxis%tics, font_size, p(1), p(2) + f%shift, self%xaxis%ticks(t)%label, &
                            trim(anchor), self%xaxis%ticks(t)%sup, 0.0_R8P)
         enddo
         call backend%end_group
      endif
      if (labels .and. self%xaxis%has_label()) then
         if (self%xaxis%tics%on_axis) then
            v1 = view3d_xyz(f, mid, 0.0_R8P, f%base_z, base=.true.)
         else
            v1 = view3d_xyz(f, mid, f%xaxis_y, f%base_z, base=.true.)
         endif
         if (xzp) then
            v1(1:2) = v1(1:2) - 3.0_R8P * f%htic * unit(1:2)
         elseif (zxp) then
            v1(2) = v1(2) - 5.0_R8P * f%htic * unit(2)
         elseif (self%xaxis%tics%on_axis) then
            v1(1:2) = v1(1:2) + 2.0_R8P * f%htic * merge(-1.0_R8P, 1.0_R8P, self%xaxis%tics%out) * unit(1:2)
         else
            v1(1:2) = v1(1:2) - 10.0_R8P * f%htic * unit(1:2)
         endif
         if (self%xaxis%tics%out) v1(1:2) = v1(1:2) - unit(1:2) * self%xaxis%tics%scale(1) * f%htic
         p = view3d_page(f, v1, truncate=.true.)
         call axis_text(p, self%xaxis%label, 1_I4P, label_turn(1_I4P, self%xaxis%lo, self%xaxis%hi))
      endif
   endif
   ! the y axis: ticks along the base edge at yaxis_x
   if ((self%yaxis%tics%mode /= TICS_NONE .or. self%yaxis%has_label()) .and. .not. f%xz_plane) then
      mid = axis_middle(self%yaxis)
      other = self%xaxis%lo + self%xaxis%hi - f%yaxis_x
      v0 = view3d_xyz(f, f%yaxis_x, mid, f%base_z, base=.true.)
      v1 = view3d_xyz(f, other, mid, f%base_z, base=.true.)
      if (f%yz_plane) v1 = view3d_xyz(f, f%yaxis_x, mid, f%z(1) + f%z(2) - f%base_z, base=.true.)
      unit = (v1 - v0) / f%xyscaler
      if (ticks .and. self%yaxis%tics%mode /= TICS_NONE) then
         call backend%begin_group('fs-yticks')
         do t = 1_I4P, size(self%yaxis%ticks, kind=I4P)
            place = self%yaxis%ticks(t)%value
            if (.not. in_range(self%yaxis, place)) cycle
            v1 = view3d_xyz(f, f%yaxis_x, place, f%base_z, base=.true.)
            if (self%grid .and. self%grid_lines(merge(2_I4P, 6_I4P, self%yaxis%ticks(t)%major))) then
               v3 = view3d_xyz(f, other, place, f%base_z, base=.true.)
               call line3(v1, v3, gcolor, self%grid_lw, self%grid_dash_array())
            endif
            if (self%grid .and. self%view3d%grid_vertical .and. &
                self%grid_lines(merge(2_I4P, 6_I4P, self%yaxis%ticks(t)%major))) then
               if (self%view3d%rot_x > 90.0_R8P .and. self%view3d%rot_x < 270.0_R8P) then
                  v2 = view3d_xyz(f, f%yaxis_x, place, zlo, base=.true.)
                  v3 = view3d_xyz(f, f%yaxis_x, place, f%ceiling_z, base=.true.)
               else
                  v2 = view3d_xyz(f, other, place, zlo, base=.true.)
                  v3 = view3d_xyz(f, other, place, f%ceiling_z, base=.true.)
               endif
               call line3(v2, v3, gcolor, self%grid_lw, self%grid_dash_array())
            endif
            if (self%yaxis%tics%on_axis .and. .not. self%xaxis%log .and. in_range(self%xaxis, 0.0_R8P)) &
               v1 = view3d_xyz(f, 0.0_R8P, place, f%base_z, base=.true.)
            sc = merge(self%yaxis%tics%scale(1), self%yaxis%tics%scale(2), self%yaxis%ticks(t)%major)
            if (self%yaxis%tics%out) sc = -sc
            call line3(v1, v1 + unit * sc * f%htic, FRAME_COLOR, 1.0_R8P, '')
            if (self%yaxis%tics%mirror) then
               v3 = view3d_xyz(f, other, place, f%base_z, base=.true.)
               if (yzp) v3 = view3d_xyz(f, other, place, f%z(1), base=.true.)
               call line3(v3, v3 - unit * sc * f%htic, FRAME_COLOR, 1.0_R8P, '')
            endif
            if (.not. self%yaxis%ticks(t)%major) cycle
            if (unit(1) * f%xscaler < -0.9_R8P) then
               anchor = 'start'
            elseif (unit(1) * f%xscaler < 0.9_R8P) then
               anchor = 'middle'
            else
               anchor = 'end'
            endif
            v2 = v1
            v2(1) = v1(1) - unit(1) * f%hchar
            v2(2) = v1(2) - unit(2) * f%vchar
            if (self%yaxis%tics%out) then
               v2(1) = v2(1) - unit(1) * f%htic * self%yaxis%tics%scale(1)
               v2(2) = v2(2) - unit(2) * f%vtic * self%yaxis%tics%scale(1)
            endif
            p = view3d_page(f, v2, truncate=.true.)
            call tick_label(backend, self%yaxis%tics, font_size, p(1), p(2) + f%shift, self%yaxis%ticks(t)%label, &
                            trim(anchor), self%yaxis%ticks(t)%sup, 0.0_R8P)
         enddo
         call backend%end_group
      endif
      if (labels .and. self%yaxis%has_label()) then
         if (self%yaxis%tics%on_axis) then
            v1 = view3d_xyz(f, 0.0_R8P, mid, f%base_z, base=.true.)
         else
            v1 = view3d_xyz(f, f%yaxis_x, mid, f%base_z, base=.true.)
         endif
         if (yzp) then
            v1(1:2) = v1(1:2) - 3.0_R8P * f%htic * unit(1:2)
         elseif (self%yaxis%tics%on_axis) then
            v1(1:2) = v1(1:2) + 2.0_R8P * f%htic * merge(-1.0_R8P, 1.0_R8P, self%yaxis%tics%out) * unit(1:2)
         else
            v1(1:2) = v1(1:2) - 10.0_R8P * f%htic * unit(1:2)
         endif
         if (self%yaxis%tics%out) v1(1:2) = v1(1:2) - unit(1:2) * self%yaxis%tics%scale(1) * f%vtic
         p = view3d_page(f, v1, truncate=.true.)
         call axis_text(p, self%yaxis%label, 2_I4P, label_turn(2_I4P, self%yaxis%lo, self%yaxis%hi))
      endif
   endif
   ! the z ticks at the z axis corner, their labels two tick lengths left (the back pass), with the surfaces
   if (.not. front .and. self%zaxis%tics%mode /= TICS_NONE .and. self%view3d%rot_x /= 0.0_R8P .and. surface) then
      call backend%begin_group('fs-zticks')
      do t = 1_I4P, size(self%zaxis%ticks, kind=I4P)
         place = view3d_lin(self%zaxis%ticks(t)%value, self%zaxis%log)
         if (.not. in_range(self%zaxis, self%zaxis%ticks(t)%value)) cycle
         if (self%zaxis%tics%on_axis) then
            v1 = view3d_xyz(f, 0.0_R8P, 0.0_R8P, place, base=.true.)
         else
            v1 = view3d_xyz(f, f%zaxis_xy(1), f%zaxis_xy(2), place, base=.true.)
         endif
         v3 = view3d_xyz(f, f%right_xy(1), f%right_xy(2), place, base=.true.)
         if (self%grid .and. merge(self%view3d%grid_z, self%view3d%grid_mz, self%zaxis%ticks(t)%major)) then
            v2 = view3d_xyz(f, f%back_xy(1), f%back_xy(2), place, base=.true.)
            call line3(v1, v2, gcolor, self%grid_lw, self%grid_dash_array())
            call line3(v2, v3, gcolor, self%grid_lw, self%grid_dash_array())
         endif
         sc = merge(self%zaxis%tics%scale(1), self%zaxis%tics%scale(2), self%zaxis%ticks(t)%major) * f%htic
         if (self%zaxis%tics%out) sc = -sc
         v2 = v1
         if (self%view3d%azimuth /= 0.0_R8P) then
            v2 = v1 + (v3 - v1) * sc / f%xyscaler
         else
            v2(1) = v1(1) + sc / f%xscaler
         endif
         call line3(v1, v2, FRAME_COLOR, 1.0_R8P, '')
         if (self%zaxis%tics%mirror) then
            if (self%view3d%azimuth /= 0.0_R8P) then
               call line3(v3, v3 + (v1 - v3) * sc / f%xyscaler, FRAME_COLOR, 1.0_R8P, '')
            else
               v2 = v3
               v2(1) = v3(1) - sc / f%xscaler
               call line3(v3, v2, FRAME_COLOR, 1.0_R8P, '')
            endif
         endif
         if (.not. self%zaxis%ticks(t)%major) cycle
         p = view3d_page(f, v1, truncate=.true.)
         if (abs(self%view3d%azimuth) > 80.0_R8P) then
            p(2) = p(2) - sign(1.0_R8P, self%view3d%azimuth) * f%vtic * 2.0_R8P * 0.01_R8P
         else
            p(1) = p(1) - f%htic * 2.0_R8P * 0.01_R8P
            if (self%zaxis%tics%out) p(1) = p(1) - f%htic * self%zaxis%tics%scale(1) * 0.01_R8P
         endif
         anchor = 'end'
         if (xzp .or. yzp) then
            ! the projections justify them as `set ztics left|right|center` (centred by the projection)
            select case (trim(self%zaxis%tics%justify))
            case ('left')
               anchor = 'start'
            case ('center')
               anchor = 'middle'
            endselect
         endif
         call tick_label(backend, self%zaxis%tics, font_size, p(1), p(2) + f%shift, self%zaxis%ticks(t)%label, &
                         trim(anchor), self%zaxis%ticks(t)%sup, 0.0_R8P)
      enddo
      call backend%end_group
   endif
   ! the zero axes: y = 0 along y, x = y = 0 along z, y = 0 along x (gnuplot's order)
   if (.not. front) then
      if (self%zero_axes(2) .and. .not. self%xaxis%log .and. in_range(self%xaxis, 0.0_R8P)) &
         call line3(view3d_xyz(f, 0.0_R8P, self%yaxis%lo, f%base_z, base=.true.), &
                    view3d_xyz(f, 0.0_R8P, self%yaxis%hi, f%base_z, base=.true.), zero_color(), self%zero_lw, &
                    zero_dashes)
      if (self%view3d%zzeroaxis .and. .not. self%xaxis%log .and. in_range(self%xaxis, 0.0_R8P)) &
         call line3(view3d_xyz(f, 0.0_R8P, 0.0_R8P, zlo, base=.true.), &
                    view3d_xyz(f, 0.0_R8P, 0.0_R8P, zhi, base=.true.), zero_color(), self%zero_lw, &
                    zero_dashes)
      if (self%zero_axes(1) .and. .not. self%yaxis%log .and. in_range(self%yaxis, 0.0_R8P)) &
         call line3(view3d_xyz(f, self%xaxis%lo, 0.0_R8P, f%base_z, base=.true.), &
                    view3d_xyz(f, self%xaxis%hi, 0.0_R8P, f%base_z, base=.true.), zero_color(), self%zero_lw, &
                    zero_dashes)
   endif
   ! the z label beside the middle of the z axis, 7 characters left (front pass)
   if (front .and. self%zaxis%has_label() .and. surface) then
      mid = 0.5_R8P * (zlo + zhi)
      if (self%zaxis%tics%on_axis) then
         p = view3d_page(f, view3d_xyz(f, 0.0_R8P, 0.0_R8P, mid, base=.true.), truncate=.true.)
         p(1) = p(1) - 5.0_R8P * f%hchar * 0.01_R8P
      else
         p = view3d_page(f, view3d_xyz(f, f%zaxis_xy(1), f%zaxis_xy(2), mid, base=.true.), truncate=.true.)
         if (abs(self%view3d%azimuth) > 80.0_R8P) then
            p(2) = p(2) - 2.0_R8P * sign(1.0_R8P, self%view3d%azimuth) * f%vchar * 0.01_R8P
         else
            p(1) = p(1) - 7.0_R8P * f%hchar * 0.01_R8P
         endif
      endif
      call axis_text(p, self%zaxis%label, 6_I4P, label_turn(6_I4P, zlo, zhi))
   endif
   contains
      subroutine plane_border
      !< The border of a plane seen edge-on (gnuplot's draw_3d_graphbox for the xz and yz projections): the rectangle of
      !< the x (y) and z ranges, its sides the border bits from the bottom left corner (yz: 8, 4, 2, 1; xz: 2, 4, 8, 1).
      real(R8P)    :: r(3, 5) !< Corners in the view.
      integer(I4P) :: bits(4) !< Border bit of each side (from 0).
      integer(I4P) :: k       !< Side counter.

      if (yzp) then
         r(:, 1) = view3d_xyz(f, f%yaxis_x, self%yaxis%lo, f%z(1), base=.true.)
         r(:, 2) = view3d_xyz(f, f%yaxis_x, self%yaxis%hi, f%z(1), base=.true.)
         r(:, 3) = view3d_xyz(f, f%yaxis_x, self%yaxis%hi, f%z(2), base=.true.)
         r(:, 4) = view3d_xyz(f, f%yaxis_x, self%yaxis%lo, f%z(2), base=.true.)
         bits = [3_I4P, 2_I4P, 1_I4P, 0_I4P]
      else
         r(:, 1) = view3d_xyz(f, self%xaxis%lo, f%xaxis_y, f%z(1), base=.true.)
         r(:, 2) = view3d_xyz(f, self%xaxis%hi, f%xaxis_y, f%z(1), base=.true.)
         r(:, 3) = view3d_xyz(f, self%xaxis%hi, f%xaxis_y, f%z(2), base=.true.)
         r(:, 4) = view3d_xyz(f, self%xaxis%lo, f%xaxis_y, f%z(2), base=.true.)
         bits = [1_I4P, 2_I4P, 3_I4P, 0_I4P]
      endif
      r(:, 5) = r(:, 1)
      do k = 1_I4P, 4_I4P
         if (btest(self%border, bits(k))) call line3(r(:, k), r(:, k + 1_I4P), bcolor, self%border_lw, bdash)
      enddo
      endsubroutine plane_border

      function label_turn(k, lo, hi) result(turn)
      !< Rotation of the axis label `k` (1 x, 2 y, 6 z) [deg, counterclockwise], gnuplot's: `set Xlabel rotate by A`
      !< (`rotate` 90), `rotate parallel` along the projected axis from `lo` to `hi` (linear z), the y label not
      !< rotated (its 2D default dropped) but in the yz projection.
      integer(I4P), intent(in) :: k    !< Label.
      real(R8P),    intent(in) :: lo   !< Axis start.
      real(R8P),    intent(in) :: hi   !< Axis end.
      real(R8P)                :: turn !< Rotation.
      real(R8P)                :: a(2), b(2) !< Projected axis ends [px].

      turn = 0.0_R8P
      if (self%label_parallel(k)) then
         select case (k)
         case (1_I4P)
            a = view3d_page(f, view3d_xyz(f, lo, f%xaxis_y, f%base_z, base=.true.))
            b = view3d_page(f, view3d_xyz(f, hi, f%xaxis_y, f%base_z, base=.true.))
         case (2_I4P)
            a = view3d_page(f, view3d_xyz(f, f%yaxis_x, lo, f%base_z, base=.true.))
            b = view3d_page(f, view3d_xyz(f, f%yaxis_x, hi, f%base_z, base=.true.))
         case default
            a = view3d_page(f, view3d_xyz(f, f%zaxis_xy(1), f%zaxis_xy(2), lo, base=.true.))
            b = view3d_page(f, view3d_xyz(f, f%zaxis_xy(1), f%zaxis_xy(2), hi, base=.true.))
         endselect
         turn = atan2(a(2) - b(2), b(1) - a(1)) * 180.0_R8P / PI_R8
         if (turn < -90.0_R8P) turn = turn + 180.0_R8P
         if (turn > 90.0_R8P) turn = turn - 180.0_R8P
      elseif (k == 2_I4P) then
         if (yzp) turn = merge(self%label_rotate(k), 90.0_R8P, self%label_rotated(k))
      else
         if (self%label_rotated(k)) turn = self%label_rotate(k)
      endif
      endfunction label_turn

      subroutine line3(a, b, color, lw, dashes)
      !< A line between the view points `a` and `b` (gnuplot's draw3d_line: its terminal units, truncated by
      !< draw_clip_line).
      real(R8P),        intent(in) :: a(:)   !< Start.
      real(R8P),        intent(in) :: b(:)   !< End.
      character(len=*), intent(in) :: color  !< Color.
      real(R8P),        intent(in) :: lw     !< Line width [px].
      character(len=*), intent(in) :: dashes !< Dash array.
      real(R8P)                    :: pa(2)  !< Start [px].
      real(R8P)                    :: pb(2)  !< End [px].

      pa = view3d_page(f, a, whole=.true.)
      pb = view3d_page(f, b, whole=.true.)
      call backend%polyline([pa(1), pb(1)], [pa(2), pb(2)], color, lw, dashes)
      endsubroutine line3

      subroutine vertical(corner, bit)
      !< A vertical edge at `corner` (1 z axis, 2 back, 3 right, 4 front): floor to ceiling with its border `bit`,
      !< else from the depth to the height of the surfaces there (gnuplot's VERTICAL), with the base drawn.
      integer(I4P), intent(in) :: corner !< Corner.
      integer(I4P), intent(in) :: bit    !< Border bit (from 0).
      integer(I4P)             :: i, j   !< Height indices.

      if (btest(self%border, bit)) then
         call line3(bottom(:, corner), top(:, corner), bcolor, self%border_lw, bdash)
         return
      endif
      i = corner_index(corners(1, corner), self%xaxis)
      j = corner_index(corners(2, corner), self%yaxis)
      if (heights(i, j) /= depths(i, j) .and. (self%xaxis%tics%mode /= TICS_NONE .or. &
          self%yaxis%tics%mode /= TICS_NONE .or. iand(self%border, 15_I4P) /= 0_I4P)) &
         call line3(view3d_xyz(f, corners(1, corner), corners(2, corner), depths(i, j), base=.true.), &
                    view3d_xyz(f, corners(1, corner), corners(2, corner), heights(i, j), base=.true.), bcolor, &
                    self%border_lw, bdash)
      endsubroutine vertical

      subroutine axis_text(at, string, k, turn)
      !< Axis label `k` (1 x, 2 y, 6 z) anchored at `at` [px] (gnuplot's write_label: centred, its first line at the
      !< anchor), moved by its offset [characters, y up], in its font and color, rotated by `turn` [deg,
      !< counterclockwise] about the anchor (its vertical centring along the rotated text).
      real(R8P),        intent(in) :: at(2)  !< Anchor [px].
      character(len=*), intent(in) :: string !< Label.
      integer(I4P),     intent(in) :: k      !< Label.
      real(R8P),        intent(in) :: turn   !< Rotation [deg, counterclockwise].
      real(R8P)                    :: px     !< Abscissa [px].
      real(R8P)                    :: py     !< Ordinate [px].
      real(R8P)                    :: a      !< Rotation [rad].

      px = at(1) + self%label_offset(1, k) * f%hchar * 0.01_R8P
      py = at(2) - self%label_offset(2, k) * f%vchar * 0.01_R8P + f%shift
      backend%literal = self%label_plain(k)
      backend%boxed = btest(self%label_boxed, k - 1_I4P)
      backend%font = self%label_font(k)
      if (turn /= 0.0_R8P) then
         a = turn * PI_R8 / 180.0_R8P
         px = px + f%shift * sin(a)
         py = py - f%shift + f%shift * cos(a)
         if (len_trim(self%label_color(k)) > 0) then
            call backend%text(px, py, string, 'middle', rotate=-turn, color=trim(self%label_color(k)))
         else
            call backend%text(px, py, string, 'middle', rotate=-turn)
         endif
      elseif (len_trim(self%label_color(k)) > 0) then
         call text_rows(backend, px, py, string, 'middle', f%vchar * 0.01_R8P, trim(self%label_color(k)))
      else
         call text_rows(backend, px, py, string, 'middle', f%vchar * 0.01_R8P, '')
      endif
      backend%literal = .false.
      backend%boxed = .false.
      backend%font = font_object()
      endsubroutine axis_text

      function zero_color() result(color)
      !< Color of the zero axes.
      character(len=:), allocatable :: color !< Color.

      color = FRAME_COLOR
      if (allocated(self%zero_lc)) color = self%zero_lc
      endfunction zero_color
   endsubroutine draw_view3d_frame


   subroutine draw_titles_at3d(self, backend, f, raw, font_size)
   !< The titles placed `at beginning|end` of 3D surfaces (gnuplot's attach_title_to_plot): beside the first or the last
   !< point in range of the series' first scan (gnuplot's first iso-curve), projected by the view `f`.
   class(axes_state),    intent(in)    :: self      !< Panel.
   class(backend_object), intent(inout) :: backend   !< Output device.
   type(view3d_frame),    intent(in)    :: f         !< The view.
   type(series_object),   intent(in)    :: raw(:)    !< Series before their projection.
   real(R8P),             intent(in)    :: font_size !< Font size [px].
   real(R8P)                            :: p(2)      !< Title anchor [px].
   integer(I4P)                         :: s         !< Series counter.
   integer(I4P)                         :: i         !< Point counter.
   integer(I4P)                         :: i1, i2    !< First scan.
   integer(I4P)                         :: step      !< Search direction.
   logical                              :: found     !< A point in range.
   character(len=5)                     :: anchor    !< Title anchor: start or end.

   do s = 1_I4P, size(raw, kind=I4P)
      if (raw(s)%title_at /= 1_I4P .and. raw(s)%title_at /= 2_I4P) cycle
      if (len(raw(s)%title) == 0 .or. .not. allocated(raw(s)%z)) cycle
      if (size(raw(s)%z) == 0) cycle
      i1 = 1_I4P
      i2 = size(raw(s)%z, kind=I4P)
      if (allocated(raw(s)%scans)) then
         if (size(raw(s)%scans, 2) > 0) then
            i1 = raw(s)%scans(1, 1)
            i2 = raw(s)%scans(2, 1)
         endif
      endif
      step = merge(-1_I4P, 1_I4P, raw(s)%title_at == 2_I4P)
      found = .false.
      do i = merge(i2, i1, step < 0_I4P), merge(i1, i2, step < 0_I4P), step
         found = ieee_is_finite(raw(s)%x(i)) .and. ieee_is_finite(raw(s)%y(i)) .and. ieee_is_finite(raw(s)%z(i))
         if (found) found = in_range(self%xaxis, raw(s)%x(i)) .and. in_range(self%yaxis, raw(s)%y(i)) .and. &
                            in_range(self%zaxis, raw(s)%z(i))
         if (found) exit
      enddo
      if (.not. found) cycle
      p = view3d_page(f, view3d_xyz(f, raw(s)%x(i), raw(s)%y(i), raw(s)%z(i)), truncate=.true.)
      select case (raw(s)%title_justify)
      case (1_I4P)
         anchor = 'start'
      case (2_I4P)
         anchor = 'end'
      case default
         anchor = trim(merge('end  ', 'start', raw(s)%title_at == 1_I4P))
      endselect
      backend%literal = self%key_plain .or. raw(s)%title_plain
      call backend%text(p(1), p(2) + 0.35_R8P * font_size, raw(s)%title, trim(anchor))
      backend%literal = .false.
   enddo
   endsubroutine draw_titles_at3d


   pure subroutine view3d_label_offset(f, label, canvas, xaxis, yaxis, zaxis)
   !< A label's offset in axis or graph units (`first`, `graph`) in a 3D view, gnuplot's map3d_position_r: the projected
   !< distance from their origin (graph 0: the axis minima, first 0: the value 0, z in the system of y) moved into its
   !< position (screen fractions, view3d_place's), truncated to gnuplot's svg units (1/100 px). gnuplot refuses those
   !< systems mixed with `screen` or `character` ones: their part is dropped. Screen units rounded into the position
   !< too; character ones stay with the label.
   type(view3d_frame), intent(in)    :: f         !< The view.
   type(label_object), intent(inout) :: label     !< Label, its position projected already.
   real(R8P),          intent(in)    :: canvas(2) !< Page width and height [px].
   type(axis_object),  intent(in)    :: xaxis     !< x axis.
   type(axis_object),  intent(in)    :: yaxis     !< y axis.
   type(axis_object),  intent(in)    :: zaxis     !< z axis.
   type(place_object)                :: e         !< The offset's end.
   type(place_object)                :: o         !< Its origin.
   real(R8P)                         :: d(2)      !< Projected distance [px, y upward].
   logical                           :: plot(2)   !< Each coordinate in plot systems.
   integer(I4P)                      :: c         !< Coordinate.

   do c = 1_I4P, 2_I4P
      plot(c) = label%offset_system(c) == 'first' .or. label%offset_system(c) == 'graph' .or. &
                label%offset_system(c) == 'second'
   enddo
   ! screen units rounded to gnuplot's svg units (map3d_getposition's + 0.5), into the position
   do c = 1_I4P, 2_I4P
      if (label%offset_system(c) /= 'screen') cycle
      d(c) = aint(label%offset(c) * (canvas(c) * 100.0_R8P - 1.0_R8P) + sign(0.5_R8P, label%offset(c))) / 100.0_R8P
      if (c == 1_I4P) then
         label%at%x = label%at%x + d(c) / canvas(c)
      else
         label%at%y = label%at%y + d(c) / canvas(c)
      endif
      label%offset(c) = 0.0_R8P
      label%offset_system(c) = 'character'
   enddo
   if (.not. any(plot)) return
   if (.not. all(plot)) then
      do c = 1_I4P, 2_I4P
         if (plot(c)) label%offset(c) = 0.0_R8P
      enddo
      return
   endif
   e = place_object(x=label%offset(1), y=label%offset(2), z=0.0_R8P, sx=label%offset_system(1), &
                    sy=label%offset_system(2), sz=label%offset_system(2))
   if (e%sx == 'second') e%sx = 'first'
   if (e%sy == 'second') e%sy = 'first'
   if (e%sz == 'second') e%sz = 'first'
   o = e
   o%x = 0.0_R8P
   o%y = 0.0_R8P
   e = view3d_place(f, e, canvas, xaxis, yaxis, zaxis)
   o = view3d_place(f, o, canvas, xaxis, yaxis, zaxis)
   d = aint([(e%x - o%x) * canvas(1), (e%y - o%y) * canvas(2)] * 100.0_R8P) / 100.0_R8P
   label%at%x = label%at%x + d(1) / canvas(1)
   label%at%y = label%at%y + d(2) / canvas(2)
   label%offset = 0.0_R8P
   label%offset_system = 'character'
   endsubroutine view3d_label_offset


   pure function view3d_place(f, p, canvas, xaxis, yaxis, zaxis, solid) result(q)
   !< The position `p` of an annotation in a 3D view as screen fractions (gnuplot's map3d_position): page systems
   !< (`screen`, `character`) as they are; else x, y and z in axis values (`graph`: fractions of the axes; `screen` and
   !< `character` along a projected one read as graph fractions) projected by the view. In the xz and yz projections a
   !< flat position (x and y graph fractions, z 0 in the graph system) is read on the projection plane, gnuplot's:
   !< horizontally along z, vertically along x (xz) or y (yz); not the vertices of a polygon (`solid`).
   type(view3d_frame), intent(in)           :: f         !< The view.
   type(place_object), intent(in)           :: p         !< Position.
   real(R8P),          intent(in)           :: canvas(2) !< Page width and height [px].
   type(axis_object),  intent(in)           :: xaxis     !< x axis.
   type(axis_object),  intent(in)           :: yaxis     !< y axis.
   type(axis_object),  intent(in)           :: zaxis     !< z axis.
   logical,            intent(in), optional :: solid     !< A polygon vertex.
   type(place_object)                       :: q         !< Position on the page.
   real(R8P)                                :: px(2)     !< Page position [px].
   type(place_object)                       :: r         !< The position read on the projection plane.
   logical                                  :: flat      !< A flat position in a projection.

   q = p
   if ((p%sx == 'screen' .or. p%sx == 'character') .and. (p%sy == 'screen' .or. p%sy == 'character')) return
   flat = f%projection /= 0_I4P .and. p%sx == 'graph' .and. p%sy == 'graph' .and. p%sz == 'graph' .and. &
          p%z == 0.0_R8P
   if (present(solid)) flat = flat .and. .not. solid
   if (flat) then
      r = p
      r%z = p%x
      if (f%projection == 1_I4P) then
         r%x = p%y
         r%y = 0.0_R8P
      else
         r%x = 0.0_R8P
      endif
      px = view3d_page(f, view3d_xyz(f, value3(r%x, r%sx, xaxis), value3(r%y, r%sy, yaxis), &
                                     value3(r%z, r%sz, zaxis)), truncate=.true.)
   else
      px = view3d_page(f, view3d_xyz(f, value3(p%x, p%sx, xaxis), value3(p%y, p%sy, yaxis), &
                                     value3(p%z, p%sz, zaxis)), truncate=.true.)
   endif
   q%x = px(1) / canvas(1)
   q%y = 1.0_R8P - px(2) / canvas(2)
   q%sx = 'screen'
   q%sy = 'screen'
   contains
      pure function value3(v, system, axis) result(a)
      !< An axis value of the coordinate `v` in its `system`.
      real(R8P),         intent(in) :: v      !< Coordinate.
      character(len=*),  intent(in) :: system !< System.
      type(axis_object), intent(in) :: axis   !< Its axis.
      real(R8P)                     :: a      !< Axis value.

      select case (trim(system))
      case ('first', 'second')
         a = v
      case default
         if (axis%log) then
            a = 10.0_R8P ** (log10(axis%lo) + v * (log10(axis%hi) - log10(axis%lo)))
         else
            a = axis%lo + v * (axis%hi - axis%lo)
         endif
      endselect
      endfunction value3
   endfunction view3d_place


   pure subroutine view3d_shape(f, shape, canvas, xaxis, yaxis, zaxis, scale)
   !< An object of a 3D view on the page: its points projected (view3d_place), a circle's radius in x units scaled as
   !< gnuplot's (its radius_scaler: the x axis length on the page at the view `scale`); in screen fractions.
   type(view3d_frame), intent(in)    :: f         !< The view.
   type(shape_object), intent(inout) :: shape     !< Object.
   real(R8P),          intent(in)    :: canvas(2) !< Page width and height [px].
   type(axis_object),  intent(in)    :: xaxis     !< x axis.
   type(axis_object),  intent(in)    :: yaxis     !< y axis.
   type(axis_object),  intent(in)    :: zaxis     !< z axis.
   real(R8P),          intent(in)    :: scale     !< View scale.
   integer(I4P)                      :: k         !< Point counter.

   if (allocated(shape%points)) then
      do k = 1_I4P, size(shape%points, kind=I4P)
         shape%points(k) = view3d_place(f, shape%points(k), canvas, xaxis, yaxis, zaxis, &
                                        solid=shape%kind == 'polygon')
      enddo
   endif
   if (shape%size%sx == 'first' .or. shape%size%sx == 'second') then
      shape%size%x = shape%size%x * f%xscaler * scale / (xaxis%hi - xaxis%lo) * 0.01_R8P / canvas(1)
      shape%size%sx = 'screen'
   endif
   if (shape%size%sy == 'first' .or. shape%size%sy == 'second') then
      shape%size%y = shape%size%y * f%xscaler * scale / (xaxis%hi - xaxis%lo) * 0.01_R8P / canvas(2)
      shape%size%sy = 'screen'
   endif
   shape%clip = .false.
   endsubroutine view3d_shape


   subroutine hidden_quads(raw, f, series, qx, qy, depth, color, lw)
   !< The quadrangles of the grid surfaces of a 3D view with `set hidden3d` (lines and linespoints of a grid: the first
   !< `grid_scans` scans, of one length), each to be filled with the page color and stroked, painted from the farthest
   !< (`depth` the mean view z of its corners, the nearest largest): gnuplot's hidden3d by a painter's algorithm. A
   !< quadrangle facing away (clockwise on the page, the scans in gnuplot's order, data ones last first) takes the
   !< surface's underside color (`back_color`, the linetype after its own). A quadrangle with a corner undefined or
   !< outside the box is dropped. The projected lines of those surfaces are emptied in `series` (their key kept).
   type(series_object),            intent(in)    :: raw(:)    !< Series as given.
   type(view3d_frame),             intent(in)    :: f         !< The view.
   type(series_object),            intent(inout) :: series(:) !< Projected series.
   real(R8P), allocatable,         intent(out)   :: qx(:,:)   !< Page abscissae (4, quadrangle) [px].
   real(R8P), allocatable,         intent(out)   :: qy(:,:)   !< Page ordinates.
   real(R8P), allocatable,         intent(out)   :: depth(:)  !< Depths.
   character(len=24), allocatable, intent(out)   :: color(:)  !< Line colors.
   real(R8P), allocatable,         intent(out)   :: lw(:)     !< Line widths [px].
   real(R8P)                                     :: lo(3)     !< Box start (linear spaces).
   real(R8P)                                     :: hi(3)     !< Box end.
   real(R8P)                                     :: v(3, 4)   !< Corners in the view.
   real(R8P)                                     :: p(3)      !< A corner (linear spaces).
   real(R8P)                                     :: page(2)   !< A page position.
   real(R8P)                                     :: area      !< Twice the signed area on the page (y up).
   integer(I4P)                                  :: s         !< Series counter.
   integer(I4P)                                  :: nscan     !< Grid scans.
   integer(I4P)                                  :: npts      !< Points per scan.
   integer(I4P)                                  :: i, j, c   !< Counters.
   integer(I4P)                                  :: n         !< Quadrangles.
   integer(I4P)                                  :: idx(4)    !< Corner points.
   integer(I4P)                                  :: j1, j2    !< Scans of a quadrangle (gnuplot's order).
   logical                                       :: ok        !< A drawable quadrangle.

   lo = [min(f%x(1), f%x(2)), min(f%y(1), f%y(2)), min(f%z(1), f%z(2))]
   hi = [max(f%x(1), f%x(2)), max(f%y(1), f%y(2)), max(f%z(1), f%z(2))]
   n = 0_I4P
   do s = 1_I4P, size(raw, kind=I4P)
      call grid_of(raw(s), nscan, npts, ok)
      if (ok) n = n + (nscan - 1_I4P) * (npts - 1_I4P)
   enddo
   allocate(qx(4, n), qy(4, n), depth(n), color(n), lw(n))
   n = 0_I4P
   do s = 1_I4P, size(raw, kind=I4P)
      call grid_of(raw(s), nscan, npts, ok)
      if (.not. ok) cycle
      series(s)%x = ieee_value(1.0_R8P, ieee_quiet_nan) + 0.0_R8P * series(s)%x
      series(s)%y = series(s)%x
      do j = 1_I4P, nscan - 1_I4P
         ! gnuplot's order of the scans: a data item's last first
         if (raw(s)%data_scans) then
            j1 = nscan + 1_I4P - j
            j2 = nscan - j
         else
            j1 = j
            j2 = j + 1_I4P
         endif
         do i = 1_I4P, npts - 1_I4P
            idx = [raw(s)%scans(1, j1) + i - 1_I4P, raw(s)%scans(1, j1) + i, raw(s)%scans(1, j2) + i, &
                   raw(s)%scans(1, j2) + i - 1_I4P]
            ok = .true.
            do c = 1_I4P, 4_I4P
               p = [view3d_lin(raw(s)%x(idx(c)), f%log(1)), view3d_lin(raw(s)%y(idx(c)), f%log(2)), &
                    view3d_lin(raw(s)%z(idx(c)), f%log(3))]
               if (.not. all(ieee_is_finite(p))) then
                  ok = .false.
                  exit
               endif
               if (any(p < lo - 1.0e-12_R8P * (hi - lo)) .or. any(p > hi + 1.0e-12_R8P * (hi - lo))) then
                  ok = .false.
                  exit
               endif
               v(:, c) = view3d_xyz(f, p(1), p(2), p(3), linear=.true.)
            enddo
            if (.not. ok) cycle
            n = n + 1_I4P
            do c = 1_I4P, 4_I4P
               page = view3d_page(f, v(:, c), truncate=.true.)
               qx(c, n) = page(1)
               qy(c, n) = page(2)
            enddo
            depth(n) = 0.25_R8P * sum(v(3, :))
            area = 0.0_R8P
            do c = 1_I4P, 4_I4P
               area = area + v(1, c) * v(2, modulo(c, 4_I4P) + 1_I4P) - v(1, modulo(c, 4_I4P) + 1_I4P) * v(2, c)
            enddo
            color(n) = raw(s)%style%color
            if (area < 0.0_R8P .and. allocated(raw(s)%back_color)) color(n) = raw(s)%back_color
            lw(n) = raw(s)%style%linewidth
         enddo
      enddo
   enddo
   qx = qx(:, 1:n)
   qy = qy(:, 1:n)
   depth = depth(1:n)
   color = color(1:n)
   lw = lw(1:n)
   contains
      pure subroutine grid_of(one, nsc, np, yes)
      !< Whether `one` is a grid surface drawn by hidden3d: lines or linespoints, its grid scans of one length.
      type(series_object), intent(in)  :: one !< Series.
      integer(I4P),        intent(out) :: nsc !< Grid scans.
      integer(I4P),        intent(out) :: np  !< Points per scan.
      logical,             intent(out) :: yes !< A grid surface.

      yes = .false.
      nsc = 0_I4P
      np = 0_I4P
      if (.not. allocated(one%z) .or. .not. allocated(one%scans)) return
      if (one%no_surface .or. one%no_hidden) return
      if (.not. any(one%style%with == [WITH_LINES, WITH_LINESPOINTS])) return
      nsc = one%grid_scans
      if (nsc < 2_I4P .or. nsc > size(one%scans, 2)) return
      np = one%scans(2, 1) - one%scans(1, 1) + 1_I4P
      if (np < 2_I4P) return
      yes = all(one%scans(2, 1:nsc) - one%scans(1, 1:nsc) + 1_I4P == np)
      endsubroutine grid_of
   endsubroutine hidden_quads


   pure subroutine key3d_metrics(self, font_size, grid, km)
   !< gnuplot's 3D key metrics (boundary3d, do_3dkey_layout) in its svg terminal units: `km` = the key character width,
   !< an entry's height (the character height), the sample width (4 characters and a tick), a column's width (the longest
   !< title and 4 characters, the sample), the key title's height, the key's width.
   class(axes_state), intent(in)  :: self      !< Panel.
   real(R8P),          intent(in)  :: font_size !< Font size [px].
   integer(I4P),       intent(in)  :: grid(3)   !< Key entries, columns, rows.
   real(R8P),          intent(out) :: km(6)     !< Metrics [units].
   real(R8P)                       :: hchar     !< Character width.
   real(R8P)                       :: vchar     !< Character height.
   real(R8P)                       :: htic      !< Tick length.
   integer(I4P)                    :: longest   !< Longest title [characters].
   integer(I4P)                    :: s         !< Series counter.

   vchar = real(int(font_size * 0.90_R8P * 100.0_R8P + font_size * 0.25_R8P * 100.0_R8P + &
                    font_size * 0.35_R8P * 100.0_R8P, I8P), R8P)
   hchar = real(int(self%key_font%size_px(font_size) * 0.70_R8P * 100.0_R8P, I8P), R8P)
   htic = real(int(vchar, I8P) / 2_I8P, R8P)
   ! the longest title of the surfaces, not of their contour levels (gnuplot's max_ptitl_len, probed: a column of
   ! `x*y` and its levels `      50` is 3 characters wide plus 4, the sample apart)
   longest = 0_I4P
   do s = 1_I4P, size(self%series, kind=I4P)
      if (self%series(s)%contour) cycle
      if (allocated(self%series(s)%title)) longest = max(longest, len_trim(self%series(s)%title, kind=I4P))
   enddo
   km(1) = hchar
   km(2) = vchar
   km(3) = 4.0_R8P * hchar + htic
   km(4) = real(longest + 4_I4P, R8P) * hchar + km(3)
   ! a key title, blanks included (invibeta.dem's "  "), takes its row, as gnuplot's
   km(5) = 0.0_R8P
   if (allocated(self%key_title)) then
      if (len(self%key_title) > 0) km(5) = vchar
   endif
   km(6) = km(4) * real(max(grid(2), 1_I4P) - 1_I4P, R8P) + (hchar + km(3)) + hchar * real(longest + 2_I4P, R8P)
   endsubroutine key3d_metrics


   pure function map_key_entries(self, geo, key_px) result(s3)
   !< gnuplot's 3D key entries of a map view (draw_key's `sample3d`): the key character (0.7 of the key font size), the
   !< sample (4 characters and a tick), no first anchor (the texts place them), the text extent (the longest title and
   !< a character).
   class(axes_state), intent(in) :: self   !< Panel.
   type(map_geometry), intent(in) :: geo    !< The map's geometry.
   real(R8P),          intent(in) :: key_px !< Key font size [px].
   real(R8P)                      :: s3(5)  !< Entries [px].
   integer(I4P)                   :: longest !< Longest title [characters].
   integer(I4P)                   :: s      !< Series counter.

   longest = 0_I4P
   do s = 1_I4P, size(self%series, kind=I4P)
      if (allocated(self%series(s)%title)) longest = max(longest, len_trim(self%series(s)%title, kind=I4P))
   enddo
   s3(1) = real(int(key_px * 70.0_R8P, I8P), R8P) * 0.01_R8P
   s3(2) = 4.0_R8P * s3(1) + geo%vtic
   s3(3) = -huge(1.0_R8P)
   s3(4) = 0.0_R8P
   s3(5) = s3(1) * real(longest + 1_I4P, R8P)
   endfunction map_key_entries


   pure subroutine key3d_origin(self, f, km, grid, xinkey, yinkey)
   !< gnuplot's do_3dkey_layout: the anchor of the first key entry (its sample's left, its row's top) [units] in the
   !< plot bounds (gnuplot's page bounds, the key `fixed`): below the plot (`below`), centred by its parts; inside at the
   !< top or bottom, a tick length in, at the left or right; outside at the right or left, a tick length away; `at
   !< screen X,Y`, the key's top at Y and its right edge at X (its centre or left edge with `center`, `left`).
   class(axes_state), intent(in)  :: self    !< Panel.
   type(view3d_frame), intent(in)  :: f       !< The view.
   real(R8P),          intent(in)  :: km(6)   !< Key metrics (key3d_metrics).
   integer(I4P),       intent(in)  :: grid(3) !< Key entries, columns, rows.
   real(R8P),          intent(out) :: xinkey  !< First entry anchor abscissa [units].
   real(R8P),          intent(out) :: yinkey  !< Its ordinate [units].
   real(R8P)                       :: size_left  !< gnuplot's key_size_left.
   real(R8P)                       :: size_right !< gnuplot's key_size_right.
   real(R8P)                       :: height     !< Key height.
   integer(I4P)                    :: longest    !< Longest title [characters].

   longest = nint((km(4) - km(3)) / km(1)) - 4_I4P
   size_left = km(1) * real(longest + 2_I4P, R8P)
   size_right = km(1) + km(3)
   height = km(5) + km(2) * real(grid(3), R8P)
   if (self%key_at) then
      ! `set key at screen X,Y` (GPKEY_USER_PLACEMENT): the key's top at Y, its right edge (centre, left edge) at X
      xinkey = self%key_xy(1) * self%canvas(1) * 100.0_R8P - km(4) * real(max(grid(2), 1_I4P) - 1_I4P, R8P) - &
               size_right - size_left
      if (trim(self%key_h) == 'center') xinkey = xinkey + 0.5_R8P * (km(4) * real(max(grid(2), 1_I4P) - 1_I4P, R8P) &
                                                                      + size_right + size_left)
      if (trim(self%key_h) == 'left') xinkey = self%key_xy(1) * self%canvas(1) * 100.0_R8P
      xinkey = xinkey + size_left
      yinkey = self%key_xy(2) * self%canvas(2) * 100.0_R8P - km(5)
      return
   endif
   associate(xleft => f%bounds(1), xright => f%bounds(2), ybot => f%bounds(3), ytop => f%bounds(4))
      select case (self%key_place())
      case ('bottom')
         xinkey = xleft + aint((xright - xleft) * size_left / (real(max(grid(2), 1_I4P), R8P) * &
                               (size_left + size_right)))
         yinkey = ybot - km(5)
      case ('right')
         xinkey = xright + f%htic + size_left
         yinkey = ytop - f%vtic - km(5)
         if (trim(self%key_v) == 'bottom') yinkey = ybot + f%vtic + height - km(5)
      case ('left')
         xinkey = xleft - f%htic - km(6) + size_left
         yinkey = ytop - f%vtic - km(5)
         if (trim(self%key_v) == 'bottom') yinkey = ybot + f%vtic + height - km(5)
      case default
         if (trim(self%key_v) == 'top') then
            yinkey = ytop - f%vtic - km(5)
         else
            yinkey = ybot + f%vtic + height - km(5)
         endif
         if (trim(self%key_h) == 'left') then
            xinkey = xleft + f%htic + size_left
         else
            xinkey = xright - f%htic - km(6) + size_left
         endif
      endselect
   endassociate
   endsubroutine key3d_origin


   pure subroutine view3d_zextent(series, logarithmic, xaxis, yaxis, zr, found)
   !< The z extent of the 3D `series` (their finite heights, positive ones on a log axis), the autoscaling ones; a point
   !< outside the x or y range set does not count (gnuplot's store_and_update_range: "don't set y range if x is
   !< outrange").
   type(series_object), intent(in)  :: series(:)   !< Series.
   logical,             intent(in)  :: logarithmic !< A log z axis.
   type(axis_object),   intent(in)  :: xaxis       !< x axis.
   type(axis_object),   intent(in)  :: yaxis       !< y axis.
   real(R8P),           intent(out) :: zr(2)       !< Smallest and largest height.
   logical,             intent(out) :: found       !< Any height.
   integer(I4P)                     :: s           !< Series counter.
   integer(I4P)                     :: i           !< Point counter.

   zr = [huge(1.0_R8P), -huge(1.0_R8P)]
   found = .false.
   do s = 1_I4P, size(series, kind=I4P)
      if (.not. allocated(series(s)%z) .or. series(s)%noautoscale) cycle
      do i = 1_I4P, size(series(s)%z, kind=I4P)
         if (.not. ieee_is_finite(series(s)%z(i))) cycle
         if (.not. point_in_xy(series(s), i, xaxis, yaxis)) cycle
         if (logarithmic .and. series(s)%z(i) <= 0.0_R8P) cycle
         zr(1) = min(zr(1), series(s)%z(i))
         zr(2) = max(zr(2), series(s)%z(i))
         found = .true.
      enddo
      ! the tips of 3D vectors (gnuplot's autoscale over both ends)
      if (allocated(series(s)%ztips)) then
         do i = 1_I4P, size(series(s)%ztips, kind=I4P)
            if (.not. ieee_is_finite(series(s)%ztips(i))) cycle
            if (logarithmic .and. series(s)%ztips(i) <= 0.0_R8P) cycle
            zr(1) = min(zr(1), series(s)%ztips(i))
            zr(2) = max(zr(2), series(s)%ztips(i))
            found = .true.
         enddo
      endif
      ! the ends of zerrorfill's errors (gnuplot's zlow, zhigh autoscale z)
      if (allocated(series(s)%zlow) .and. allocated(series(s)%zhigh)) then
         do i = 1_I4P, min(size(series(s)%zlow, kind=I4P), size(series(s)%zhigh, kind=I4P))
            if (.not. point_in_xy(series(s), i, xaxis, yaxis)) cycle
            if (ieee_is_finite(series(s)%zlow(i)) .and. .not. (logarithmic .and. series(s)%zlow(i) <= 0.0_R8P)) then
               zr(1) = min(zr(1), series(s)%zlow(i))
               zr(2) = max(zr(2), series(s)%zlow(i))
               found = .true.
            endif
            if (ieee_is_finite(series(s)%zhigh(i)) .and. .not. (logarithmic .and. series(s)%zhigh(i) <= 0.0_R8P)) then
               zr(1) = min(zr(1), series(s)%zhigh(i))
               zr(2) = max(zr(2), series(s)%zhigh(i))
               found = .true.
            endif
         enddo
      endif
   enddo
   if (.not. found) zr = [-10.0_R8P, 10.0_R8P]
   ! impulses and boxes reach z = 0 on a linear axis (gnuplot's range fiddling)
   if (.not. logarithmic .and. any([(allocated(series(s)%z) .and. any(series(s)%style%with == [WITH_IMPULSES, WITH_BOXES]) &
                                    .and. .not. series(s)%noautoscale, s = 1_I4P, size(series, kind=I4P))])) then
      zr(1) = min(zr(1), 0.0_R8P)
      zr(2) = max(zr(2), 0.0_R8P)
   endif
   endsubroutine view3d_zextent


   pure function point_in_xy(one, i, xaxis, yaxis) result(inside)
   !< Whether point `i` of `one` lies within the x and y ranges set (a point without coordinates counts).
   type(series_object), intent(in) :: one    !< Series.
   integer(I4P),        intent(in) :: i      !< Point.
   type(axis_object),   intent(in) :: xaxis  !< x axis.
   type(axis_object),   intent(in) :: yaxis  !< y axis.
   logical                         :: inside !< Within.

   inside = .true.
   if (allocated(one%x)) then
      if (i <= size(one%x, kind=I4P)) then
         if (ieee_is_finite(one%x(i))) inside = in_set_range(xaxis, one%x(i))
      endif
   endif
   if (.not. inside) return
   if (allocated(one%y)) then
      if (i <= size(one%y, kind=I4P)) then
         if (ieee_is_finite(one%y(i))) inside = in_set_range(yaxis, one%y(i))
      endif
   endif
   endfunction point_in_xy


   pure function axis_middle(axis) result(mid)
   !< The middle of `axis` (in its linear space: the geometric middle of a log axis).
   type(axis_object), intent(in) :: axis !< Axis.
   real(R8P)                     :: mid  !< Middle value.

   if (axis%log) then
      mid = 10.0_R8P ** (0.5_R8P * (log10(axis%lo) + log10(axis%hi)))
   else
      mid = 0.5_R8P * (axis%lo + axis%hi)
   endif
   endfunction axis_middle


   pure function corner_index(v, axis) result(i)
   !< gnuplot's MAP_HEIGHT_X: 2 for a value at the far end of `axis` (beyond 0.9 of it), else 1.
   real(R8P),         intent(in) :: v    !< Value.
   type(axis_object), intent(in) :: axis !< Axis.
   integer(I4P)                  :: i    !< Index.

   i = merge(2_I4P, 1_I4P, (v - axis%lo) / (axis%hi - axis%lo) > 0.9_R8P)
   endfunction corner_index


   pure subroutine corner_heights(series, f, xaxis, yaxis, heights, depths)
   !< The highest and lowest surface points at the xy corners of the box (gnuplot's check_corner_height): the first and
   !< last points of the first and last grid scans of every surface, when they lie on a corner; the base plane else.
   type(series_object), intent(in)  :: series(:)     !< Series as given.
   type(view3d_frame),  intent(in)  :: f             !< The view.
   type(axis_object),   intent(in)  :: xaxis         !< x axis.
   type(axis_object),   intent(in)  :: yaxis         !< y axis.
   real(R8P),           intent(out) :: heights(2, 2) !< Highest point per corner (linear z).
   real(R8P),           intent(out) :: depths(2, 2)  !< Lowest point per corner.
   integer(I4P)                     :: s             !< Series counter.
   integer(I4P)                     :: last          !< Last grid scan.
   integer(I4P)                     :: ends(4)       !< The corner point indices.
   integer(I4P)                     :: e             !< Counter.
   integer(I4P)                     :: i, j          !< Corner indices.
   real(R8P)                        :: z             !< Height (linear).

   heights = f%base_z
   depths = f%base_z
   do s = 1_I4P, size(series, kind=I4P)
      if (.not. allocated(series(s)%z) .or. .not. allocated(series(s)%scans)) cycle
      if (size(series(s)%scans, 2) == 0) cycle
      last = max(1_I4P, series(s)%grid_scans)
      if (series(s)%style%with == WITH_MASK) cycle
      ends = [series(s)%scans(1, 1), series(s)%scans(2, 1), series(s)%scans(1, last), series(s)%scans(2, last)]
      do e = 1_I4P, 4_I4P
         associate(x => series(s)%x(ends(e)), y => series(s)%y(ends(e)), zz => series(s)%z(ends(e)))
            if (.not. (ieee_is_finite(x) .and. ieee_is_finite(y) .and. ieee_is_finite(zz))) cycle
            if (.not. (in_range(xaxis, x) .and. in_range(yaxis, y))) cycle
            if (.not. ((abs(x - xaxis%lo) < 1.0e-8_R8P .or. abs(x - xaxis%hi) < 1.0e-8_R8P) .and. &
                       (abs(y - yaxis%lo) < 1.0e-8_R8P .or. abs(y - yaxis%hi) < 1.0e-8_R8P))) cycle
            z = view3d_lin(zz, f%log(3))
            if (z < min(f%z(1), f%z(2)) .or. z > max(f%z(1), f%z(2))) cycle
            i = corner_index(x, xaxis)
            j = corner_index(y, yaxis)
            heights(i, j) = max(heights(i, j), z)
            depths(i, j) = min(depths(i, j), z)
         endassociate
      enddo
   enddo
   endsubroutine corner_heights


   subroutine view3d_project(series, f, surface, hidden)
   !< The 3D `series` projected on the page by the view `f` (project_series).
   type(series_object), intent(inout) :: series(:) !< Series.
   type(view3d_frame),  intent(in)    :: f         !< The view.
   logical,             intent(in)    :: surface   !< Surfaces drawn.
   logical,             intent(in)    :: hidden    !< `set hidden3d`.
   real(R8P)                          :: lo(3)     !< Box start (linear spaces).
   real(R8P)                          :: hi(3)     !< Box end.
   integer(I4P)                       :: s         !< Series counter.

   lo = [min(f%x(1), f%x(2)), min(f%y(1), f%y(2)), min(f%z(1), f%z(2))]
   hi = [max(f%x(1), f%x(2)), max(f%y(1), f%y(2)), max(f%z(1), f%z(2))]
   do s = 1_I4P, size(series, kind=I4P)
      if (.not. allocated(series(s)%z)) cycle
      if (series(s)%contour_base) then
         ! the base plane may lie out of the z range (gnuplot's base_z below it by default): its contours kept
         call project_series(series(s), f, surface, [lo(1), lo(2), min(lo(3), f%base_z)], &
                             [hi(1), hi(2), max(hi(3), f%base_z)], hidden)
      else
         call project_series(series(s), f, surface, lo, hi, hidden)
      endif
   enddo
   endsubroutine view3d_project


   subroutine project_series(one, f, surface, lo, hi, hidden)
   !< A 3D series projected on the page by the view `f` (gnuplot's map3d_xy, truncated to its terminal units): its x
   !< and y become page coordinates [px] (y negated, for the page axes of render_view3d). Points, dots and labels keep
   !< their points (out of the box `lo`-`hi`: undefined); lines and linespoints are their scans, then the crossing
   !< curves of a data grid (gnuplot's iso-curves), each segment clipped to the box (a segment from inside to outside
   !< ends on the box, one outside altogether is dropped); impulses are segments from z = 0 (clipped to the z range) to
   !< the point. Circles are their centres in the box, the radius made pixels; vectors run from the point to the tip,
   !< clipped to the box (`hidden`, `set hidden3d`: one with an end out of it is dropped, gnuplot's hidden3d edges). The
   !< per point arrays follow their points. `surface` false (`unset surface`) leaves the lines and points undrawn.
   type(series_object), intent(inout) :: one       !< Series.
   type(view3d_frame),  intent(in)    :: f         !< The view.
   logical,             intent(in)    :: surface   !< Surfaces drawn.
   real(R8P),           intent(in)    :: lo(3)     !< Box start (linear spaces).
   real(R8P),           intent(in)    :: hi(3)     !< Box end.
   logical,             intent(in)    :: hidden    !< `set hidden3d`.
   real(R8P), allocatable             :: px(:)     !< Projected abscissae.
   real(R8P), allocatable             :: py(:)     !< Projected ordinates.
   integer(I4P), allocatable          :: origin(:) !< The point each projected one comes from (0: a break).
   real(R8P)                          :: a(3)      !< Segment start (linear).
   real(R8P)                          :: b(3)      !< Segment end.
   real(R8P)                          :: t(2)      !< Clipped parameter range.
   real(R8P)                          :: q(2)      !< A page position [px].
   real(R8P)                          :: v(3)      !< A view position.
   real(R8P)                          :: zb        !< Impulse base.
   integer(I4P)                       :: n         !< Points.
   integer(I4P)                       :: m         !< Projected points.
   integer(I4P)                       :: c         !< Scan counter.
   integer(I4P)                       :: i         !< Point counter.
   integer(I4P)                       :: k         !< Point in a scan.
   integer(I4P)                       :: nscan     !< Grid scans.
   integer(I4P)                       :: npts      !< Points per grid scan.
   integer(I4P)                       :: prev      !< Previous point of a curve.
   logical                            :: open_run  !< The current polyline open at `prev`.
   logical                            :: grid      !< A data grid (scans of one length): crossing curves too.

   n = size(one%x, kind=I4P)
   select case (one%style%with)
   case (WITH_LINES, WITH_LINESPOINTS, WITH_STEPS, WITH_FSTEPS, WITH_HISTEPS)
      allocate(px(4_I4P * n + 8_I4P), py(4_I4P * n + 8_I4P), origin(4_I4P * n + 8_I4P))
      m = 0_I4P
      if ((surface .or. one%contour) .and. .not. one%no_surface) then
         if (allocated(one%scans)) then
            do c = 1_I4P, size(one%scans, 2, kind=I4P)
               call curve(one%scans(1, c), one%scans(2, c), 1_I4P)
            enddo
            ! a grid of scans (data, a library grid; a function's crossing curves are scans already): the crossing
            ! curves, point by point across the scans
            nscan = one%grid_scans
            grid = nscan > 1_I4P .and. nscan == size(one%scans, 2)
            if (grid) then
               npts = one%scans(2, 1) - one%scans(1, 1) + 1_I4P
               grid = all(one%scans(2, 1:nscan) - one%scans(1, 1:nscan) + 1_I4P == npts)
            endif
            if (grid) then
               if (size(px) < m + nscan * npts * 3_I4P + npts) call grow(m + nscan * npts * 3_I4P + npts)
               do k = npts - 1_I4P, 0_I4P, -1_I4P
                  call cross(k, nscan)
               enddo
            endif
         else
            call curve(1_I4P, n, 1_I4P)
         endif
      endif
      call replace(m)
   case (WITH_IMPULSES)
      allocate(px(3_I4P * n + 1_I4P), py(3_I4P * n + 1_I4P), origin(3_I4P * n + 1_I4P))
      m = 0_I4P
      do i = 1_I4P, n
         a = point(i)
         if (.not. all(ieee_is_finite(a))) cycle
         if (a(1) < lo(1) .or. a(1) > hi(1) .or. a(2) < lo(2) .or. a(2) > hi(2)) cycle
         zb = min(max(0.0_R8P, lo(3)), hi(3))
         if (f%log(3)) zb = lo(3)
         b = [a(1), a(2), zb]
         t = [0.0_R8P, 1.0_R8P]
         if (.not. clipped(b, a, t)) cycle
         call put_break
         call put(b + t(1) * (a - b), i)
         call put(b + t(2) * (a - b), i)
      enddo
      call replace(m)
      one%style%with = WITH_LINES
   case (WITH_POINTS, WITH_DOTS, WITH_LABELS)
      allocate(px(n), py(n))
      do i = 1_I4P, n
         a = point(i)
         px(i) = ieee_value(1.0_R8P, ieee_quiet_nan)
         py(i) = px(i)
         if (.not. (surface .and. .not. one%no_surface) .and. one%style%with /= WITH_LABELS) cycle
         if (.not. all(ieee_is_finite(a))) cycle
         if (.not. inbox(a)) cycle
         q = view3d_page(f, view3d_xyz(f, a(1), a(2), a(3), linear=.true.), truncate=.true.)
         px(i) = q(1)
         py(i) = -q(2)
      enddo
      call move_alloc(px, one%x)
      call move_alloc(py, one%y)
   case (WITH_CIRCLES)
      ! the centres as points; the radius in x units made page pixels by the x scale of the view (gnuplot's
      ! radius_scaler: the x axis normalized to -1..1, times the view's scale and xscaler), the circles round on the page
      allocate(px(n), py(n), one%depth(n))
      one%depth = 0.0_R8P
      do i = 1_I4P, n
         a = point(i)
         px(i) = ieee_value(1.0_R8P, ieee_quiet_nan)
         py(i) = px(i)
         if (.not. (surface .and. .not. one%no_surface)) cycle
         if (.not. all(ieee_is_finite(a))) cycle
         if (.not. inbox(a)) cycle
         v = view3d_xyz(f, a(1), a(2), a(3), linear=.true.)
         q = view3d_page(f, v, truncate=.true.)
         px(i) = q(1)
         py(i) = -q(2)
         one%depth(i) = v(3)
      enddo
      if (allocated(one%radius)) then
         where (ieee_is_finite(one%radius)) &
            one%radius = abs(one%radius) * f%scale3d(1) * norm2(f%mat(1, 1:3)) * f%xscaler * 0.01_R8P
      endif
      call move_alloc(px, one%x)
      call move_alloc(py, one%y)
   case (WITH_VECTORS)
      ! each vector from its point to its tip (x + dx, y + dy, z + dz), clipped to the box, both ends projected
      allocate(px(n), py(n), one%depth(n))
      one%depth = 0.0_R8P
      do i = 1_I4P, n
         px(i) = ieee_value(1.0_R8P, ieee_quiet_nan)
         py(i) = px(i)
         if (.not. (surface .and. .not. one%no_surface)) cycle
         if (.not. allocated(one%tips)) cycle
         a = point(i)
         if (allocated(one%ztips)) then
            b = [view3d_lin(one%tips(1, i), f%log(1)), view3d_lin(one%tips(2, i), f%log(2)), &
                 view3d_lin(one%ztips(i), f%log(3))]
         else
            b = [view3d_lin(one%tips(1, i), f%log(1)), view3d_lin(one%tips(2, i), f%log(2)), a(3)]
         endif
         if (.not. (all(ieee_is_finite(a)) .and. all(ieee_is_finite(b)))) cycle
         if (hidden .and. .not. (inbox(a) .and. inbox(b))) cycle
         t = [0.0_R8P, 1.0_R8P]
         if (.not. clipped(a, b, t)) cycle
         v = view3d_xyz(f, a(1) + t(1) * (b(1) - a(1)), a(2) + t(1) * (b(2) - a(2)), a(3) + t(1) * (b(3) - a(3)), &
                        linear=.true.)
         q = view3d_page(f, v)
         px(i) = q(1)
         py(i) = -q(2)
         one%depth(i) = v(3)
         v = view3d_xyz(f, a(1) + t(2) * (b(1) - a(1)), a(2) + t(2) * (b(2) - a(2)), a(3) + t(2) * (b(3) - a(3)), &
                        linear=.true.)
         q = view3d_page(f, v)
         one%tips(1, i) = q(1)
         one%tips(2, i) = -q(2)
         one%depth(i) = min(one%depth(i), v(3))
      enddo
      call move_alloc(px, one%x)
      call move_alloc(py, one%y)
   case default
      ! not drawn in a 3D view yet
      one%x = ieee_value(1.0_R8P, ieee_quiet_nan) + 0.0_R8P * one%x
      one%y = one%x
   endselect
   contains
      function point(j) result(p)
      !< Point `j` of the series in the linear spaces of the axes.
      integer(I4P), intent(in) :: j    !< Point.
      real(R8P)                :: p(3) !< Point.

      p = [view3d_lin(one%x(j), f%log(1)), view3d_lin(one%y(j), f%log(2)), &
           view3d_lin(one%z(j), f%log(3))]
      endfunction point

      function clipped(p1, p2, range) result(visible)
      !< Clip the segment `p1`-`p2` to the box (Liang-Barsky): `range` narrowed to its visible part.
      real(R8P), intent(in)    :: p1(3)    !< Start.
      real(R8P), intent(in)    :: p2(3)    !< End.
      real(R8P), intent(inout) :: range(2) !< Parameter range.
      logical                  :: visible  !< Any part visible.
      real(R8P)                :: d        !< Direction component.
      real(R8P)                :: r        !< Crossing parameter.
      integer(I4P)             :: axis     !< Axis counter.

      visible = .true.
      do axis = 1_I4P, 3_I4P
         d = p2(axis) - p1(axis)
         if (d == 0.0_R8P) then
            if (p1(axis) < lo(axis) .or. p1(axis) > hi(axis)) visible = .false.
            cycle
         endif
         r = (lo(axis) - p1(axis)) / d
         if (d > 0.0_R8P) then
            range(1) = max(range(1), r)
         else
            range(2) = min(range(2), r)
         endif
         r = (hi(axis) - p1(axis)) / d
         if (d > 0.0_R8P) then
            range(2) = min(range(2), r)
         else
            range(1) = max(range(1), r)
         endif
      enddo
      visible = visible .and. range(1) <= range(2)
      endfunction clipped

      function inbox(p) result(yes)
      !< Whether `p` lies in the box.
      real(R8P), intent(in) :: p(3) !< Point.
      logical               :: yes  !< Inside.

      yes = all(p >= lo - 1.0e-12_R8P * (hi - lo)) .and. all(p <= hi + 1.0e-12_R8P * (hi - lo))
      endfunction inbox

      subroutine curve(first, last, step)
      !< The points `first` to `last` (by `step`) of the series as a curve, segment by segment clipped to the box; a
      !< segment with both ends outside is dropped (gnuplot's clip one, not two).
      integer(I4P), intent(in) :: first !< First point.
      integer(I4P), intent(in) :: last  !< Last point.
      integer(I4P), intent(in) :: step  !< Step.
      integer(I4P)             :: j     !< Point counter.

      open_run = .false.
      prev = 0_I4P
      do j = first, last, step
         call segment_to(j)
      enddo
      endsubroutine curve

      subroutine cross(k0, nsc)
      !< The crossing curve through point `k0` (from 0) of each of the `nsc` grid scans, from the last scan.
      integer(I4P), intent(in) :: k0  !< Point within a scan.
      integer(I4P), intent(in) :: nsc !< Scans.
      integer(I4P)             :: j   !< Scan counter.

      open_run = .false.
      prev = 0_I4P
      do j = nsc, 1_I4P, -1_I4P
         call segment_to(one%scans(1, j) + k0)
      enddo
      endsubroutine cross

      subroutine segment_to(j)
      !< Extend the current curve to point `j`.
      integer(I4P), intent(in) :: j  !< Point.
      real(R8P)                :: e(3) !< Point.
      real(R8P)                :: g(3) !< Previous point.

      e = point(j)
      if (.not. all(ieee_is_finite(e))) then
         open_run = .false.
         prev = 0_I4P
         return
      endif
      if (prev == 0_I4P) then
         prev = j
         if (inbox(e)) then
            call put_break
            call put(e, j)
            open_run = .true.
         endif
         return
      endif
      g = point(prev)
      if (inbox(g) .and. inbox(e)) then
         if (.not. open_run) then
            call put_break
            call put(g, prev)
         endif
         call put(e, j)
         open_run = .true.
      elseif (inbox(g) .or. inbox(e)) then
         t = [0.0_R8P, 1.0_R8P]
         if (clipped(g, e, t)) then
            if (.not. open_run) then
               call put_break
               call put(g + t(1) * (e - g), prev)
            endif
            call put(g + t(2) * (e - g), j)
            open_run = inbox(e)
         endif
      else
         open_run = .false.
      endif
      prev = j
      endsubroutine segment_to

      subroutine put(p, j)
      !< Append the projection of `p` (from point `j`).
      real(R8P),    intent(in) :: p(3) !< Point (linear spaces).
      integer(I4P), intent(in) :: j    !< Source point.
      real(R8P)                :: w(2) !< Page position.

      if (m + 1_I4P > size(px)) call grow(2_I4P * size(px) + 8_I4P)
      w = view3d_page(f, view3d_xyz(f, p(1), p(2), p(3), linear=.true.), truncate=.true.)
      m = m + 1_I4P
      px(m) = w(1)
      py(m) = -w(2)
      origin(m) = j
      endsubroutine put

      subroutine put_break
      !< Append a break (unless at the start or after one).
      if (m == 0_I4P) return
      if (origin(m) == 0_I4P) return
      if (m + 1_I4P > size(px)) call grow(2_I4P * size(px) + 8_I4P)
      m = m + 1_I4P
      px(m) = ieee_value(1.0_R8P, ieee_quiet_nan)
      py(m) = px(m)
      origin(m) = 0_I4P
      endsubroutine put_break

      subroutine grow(size_new)
      !< Grow the buffers to `size_new`.
      integer(I4P), intent(in)  :: size_new !< New size.
      real(R8P), allocatable    :: r(:)     !< Buffer.
      integer(I4P), allocatable :: o(:)     !< Buffer.

      if (size_new <= size(px)) return
      allocate(r(size_new))
      r(1:m) = px(1:m)
      call move_alloc(r, px)
      allocate(r(size_new))
      r(1:m) = py(1:m)
      call move_alloc(r, py)
      allocate(o(size_new))
      o(1:m) = origin(1:m)
      call move_alloc(o, origin)
      endsubroutine grow

      subroutine replace(count)
      !< The series' points replaced by the `count` projected ones, its per point arrays following them.
      integer(I4P), intent(in)  :: count !< Projected points.
      integer(I4P), allocatable :: from(:) !< Source points (1 at the breaks).
      character(len=24), allocatable :: colors(:) !< Colors.

      from = max(1_I4P, origin(1:count))
      one%x = px(1:count)
      one%y = py(1:count)
      if (allocated(one%zvalues)) one%zvalues = one%zvalues(from)
      if (allocated(one%colors)) then
         colors = one%colors(from)
         call move_alloc(colors, one%colors)
      endif
      if (allocated(one%point_sizes)) one%point_sizes = one%point_sizes(from)
      if (allocated(one%point_types)) one%point_types = one%point_types(from)
      if (allocated(one%texts)) deallocate(one%texts)
      endsubroutine replace
   endsubroutine project_series

endmodule foresight_axes_3d
