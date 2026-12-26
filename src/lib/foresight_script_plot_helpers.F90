!< foresight_script_plot_helpers, extracted plot/splot option parsers, filters and samplers.
module foresight_script_plot_helpers
!< foresight_script_plot_helpers, extracted plot/splot option parsers, filters and samplers.
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite, ieee_is_nan, ieee_quiet_nan, ieee_value
use, intrinsic :: iso_fortran_env, only : error_unit, input_unit, output_unit
use foresight_axes, only : axes_names, axes_object, contour_label, surface_contours, &
                           MAX_LINETYPES, boxplot_style, boxplot_words, polar_series, &
                           spider_words, POLAR_STYLES, colormap_object
use foresight_datafile, only : datafile_object
use foresight_voxel, only : vgrid_object
use foresight_mesh_source, only : mesh_item
use foresight_mesh_xh5f, only : STEP_LAST
use foresight_expression, only : expression_host, expression_object, &
                                 list_text, push, &
                                 saved_array, saved_variable, &
                                 symbols_object, value_list, value_object, OVERFLOW_IGNORE, &
                                 OVERFLOW_FLOAT, OVERFLOW_UNDEFINED, OVERFLOW_NAN
use foresight_font, only : family_face, font_object, font_of
use foresight_annotations, only : arrow_object, label_object, pixmap_object, place_object, push, shape_object
use foresight_axis, only : axis_object
use foresight_figure, only : figure_object
use foresight_series, only : series_object
use foresight_view3d, only : view3d_object
use foresight_dgrid3d, only : dgrid3d_object, grid_series, DGRID_BOX, DGRID_CAUCHY, DGRID_EXP, DGRID_GAUSS, &
                              DGRID_HANN, DGRID_QNORM, DGRID_SPLINES
use foresight_contour, only : CONTOUR_BSPLINE, CONTOUR_CUBIC, CONTOUR_LINEAR, LEVELS_AUTO, LEVELS_DISCRETE, &
                              LEVELS_INCREMENTAL
use foresight_pm3d, only : pm3d_object, CORNERS_C1, CORNERS_GEOMEAN, CORNERS_HARMEAN, CORNERS_MAX, CORNERS_MEAN, &
                            CORNERS_MEDIAN, CORNERS_MIN, CORNERS_RMS
use foresight_markdown, only : markdown_builder
use foresight_format, only : c_real, decimal_of, decimal_str, fixed, format_check, format_decimal, gnuplot_real, int_str, &
                             real_from_decimal
use foresight_readout, only : readout_check
use foresight_png, only : png_base64
use foresight_sys, only : command_output, sleep_ms
use foresight_time, only : strptime, time_format_check
use foresight_fit, only : fit_model, fit_report, fit_result, fit_settings, levenberg_marquardt
use foresight_stats, only : stats, stats_column, stats_report, stats_result
use foresight_smooth, only : bin_values, CURVE_MODES, path_spline, smooth, smooth_curve, SMOOTH_MODES, spline_curve3d
use foresight_mathlib, only : palette_packed
use foresight_palette, only : gnuplot_color, hex_color, named_color, palette_gradient, palette_object, palette_words
use foresight_theme, only : THEMES
use foresight_style, only : dash_table, default_color, fill_style, &
                            gnuplot_abbreviates, sequence_colors, style_name, style_object, style_with, &
                            STYLE_NAMES, WITH_GAUGE, WITH_PARALLELAXES, WITH_PIE, WITH_RADAR, WITH_ROSE, WITH_SPIDERPLOT, &
                            FILL_SOLID, FILL_PATTERN, WITH_BOXES, WITH_FILLEDCURVES, WITH_HISTOGRAMS, WITH_LABELS, &
                            WITH_XERRORBARS, WITH_MASK, &
                            WITH_XERRORLINES, &
                            WITH_XYERRORBARS, WITH_XYERRORLINES, WITH_YERRORBARS, WITH_YERRORLINES, &
                            WITH_POINTS, WITH_LINESPOINTS, WITH_LINES
use foresight_png, only : base64_encode, png_read
use foresight_buffer, only : byte_buffer
use foresight_sort, only : sorted
use foresight_hulls, only : concave_hull, convex_hull, delaunay_triangles, expand_hull
use foresight_ticks, only : MINOR_AUTO, MINOR_DEFAULT, MINOR_NONE, push, tic_item, tics_object, TICS_NONE
use foresight_tokens, only : brace_balance, push, split_statements, strip_comment, token_object, tokenize, TOKEN_COMMA, &
                             TOKEN_RANGE, TOKEN_STRING, TOKEN_WORD, UNAME_CHARS, UNAME_START
use penf, only : I1P, I4P, I8P, R4P, R8P

use foresight_script_state
use foresight_script_util


implicit none
private
public :: watch_hits
public :: watch_output
public :: write_table
public :: arrow_styles_last
public :: arrow_word
public :: color_last
public :: curve_filter
public :: fill_last
public :: fill_words
public :: function_rows
public :: gauge_range
public :: head_last
public :: head_size_option
public :: header_title
public :: hull_filter
public :: inline_end
public :: inline_range
public :: iteration_end
public :: iteration_start
public :: label_option
public :: named_index
public :: new_histogram
public :: next_values
public :: paint_last
public :: path_filter
public :: pseudo_rows
public :: sample_functions
public :: sample_grid
public :: sampling_range
public :: scan_numbers
public :: split_xtic
public :: substring_range
public :: surface_grid
public :: surface_range
public :: third_field
public :: title_place
public :: variable_colors
public :: watch_option
public :: zsort_filter

contains
   function watch_option(i, iomsg, iostat, self, tokens) result(ok)
   !< `watch TARGET` at token `i` (left on its last token): x=V, y=V, z=V (V an expression), or mouse (ignored).
   integer(I4P), intent(inout) :: i
   character(len=:), allocatable, intent(inout) :: iomsg
   integer(I4P),                  intent(inout) :: iostat
   class(script_state),           intent(inout) :: self
   type(token_object),            intent(in)    :: tokens(:)
   logical                       :: ok     !< Well formed.
   character(len=:), allocatable :: target !< Target text.
   character(len=:), allocatable :: value  !< Its value's expression.
   type(value_object)            :: typed  !< Its value.
   type(watch_object)            :: w      !< The watchpoint.

   ok = .false.
   if (i >= size(tokens, kind=I4P)) then
      call fail('plot: watch x=V, y=V, z=V or mouse expected', iostat, iomsg)
      return
   endif
   i = i + 1_I4P
   target = tokens(i)%text
   if (target == 'mouse') then
      ok = .true.
      return
   endif
   value = ''
   if (index(target, '=') == 2) then
      value = target(3:)
      target = target(1:1)
   elseif (i < size(tokens, kind=I4P)) then
      if (tokens(i + 1_I4P)%text == '=') i = i + 1_I4P
   endif
   if (len(value) == 0 .and. i < size(tokens, kind=I4P)) then
      i = i + 1_I4P
      value = tokens(i)%text
   endif
   if (.not. is_word(target, 'x y z') .or. len(value) == 0) then
      call fail('plot: watch x=V, y=V, z=V or mouse expected (a function target is not supported)', iostat, iomsg)
      return
   endif
   call self%symbols%evaluate_constant(value, typed, iostat, iomsg, &
                                       degrees=self%figure%panels(self%figure%current)%degrees, host=self)
   if (iostat /= 0_I4P) then
      iomsg = 'plot: watch: '//iomsg
      return
   endif
   w%panel = self%figure%current
   ! the item's curve: the series it adds next
   w%series = 1_I4P
   if (allocated(self%figure%panels(self%figure%current)%series)) &
      w%series = size(self%figure%panels(self%figure%current)%series, kind=I4P) + 1_I4P
   w%axis = index('xyz', target)
   w%target = typed%r
   if (typed%is_int) w%target = real(typed%i, R8P)
   w%number = size(self%watches, kind=I4P) + 1_I4P
   allocate(w%hits(2, 0))
   self%watches = [self%watches, w]
   ok = .true.
   endfunction watch_option


   subroutine function_rows(rows, grid_rows, self, uv_given, uv_inline)
   !< The rows of a splot function, as gnuplot 6.0 samples it (plot3d.c, calculate_set_of_isolines): `set isosamples
   !< N1,N2` iso-curves of y (N2 of them, `set samples` S1 points along x each) then N1 iso-curves of x (S2 points
   !< along y each), over the x and y ranges (inline, set, the data so far when autoscaled, [-10:10] without); the
   !< columns x and y, a blank line after each curve. The first N2 curves are the surface grid (`grid_rows`).
   integer(I4P), intent(inout) :: grid_rows
   class(script_state),           intent(inout) :: self
   logical, intent(inout) :: uv_given(2, 2)
   real(R8P), intent(inout) :: uv_inline(2, 2)
   character(len=:), allocatable, intent(out) :: rows   !< Rows.
   character(len=:), allocatable              :: buffer !< Rows being built.
   integer(I4P)                               :: used   !< Its length used.
   real(R8P)                                  :: lo(2)  !< Range starts, x and y.
   real(R8P)                                  :: hi(2)  !< Range ends.
   real(R8P)                                  :: u      !< x sample.
   real(R8P)                                  :: v      !< y sample.
   integer(I4P)                               :: j      !< Curve counter.
   integer(I4P)                               :: k      !< Sample counter.
   integer(I4P)                               :: along  !< Samples along a grid curve.
   logical                                    :: hidden !< `set hidden3d`.

   call surface_range(1_I4P, lo(1), hi(1), self, uv_given, uv_inline)
   call surface_range(2_I4P, lo(2), hi(2), self, uv_given, uv_inline)
   ! gnuplot's samples, min + i step with the step computed first, written to the last bit
   used = 0_I4P
   ! set hidden3d: the grid alone, its curves of N1 points (gnuplot's iso_samples_1), no crossing curves
   hidden = self%figure%panels(self%figure%current)%view3d%hidden3d
   along = self%samples
   if (hidden) along = self%isosamples1
   do j = 0_I4P, self%isosamples - 1_I4P
      v = lo(2) + real(j, R8P) * ((hi(2) - lo(2)) / real(self%isosamples - 1_I4P, R8P))
      do k = 0_I4P, along - 1_I4P
         u = lo(1) + real(k, R8P) * ((hi(1) - lo(1)) / real(along - 1_I4P, R8P))
         call append_text(buffer, used, exact_real(u)//' '//exact_real(v)//new_line('a'))
      enddo
      call append_text(buffer, used, new_line('a'))
   enddo
   if (hidden) then
      rows = buffer(1:used)
      grid_rows = self%isosamples
      return
   endif
   do j = 0_I4P, self%isosamples1 - 1_I4P
      u = lo(1) + real(j, R8P) * ((hi(1) - lo(1)) / real(self%isosamples1 - 1_I4P, R8P))
      do k = 0_I4P, self%samples2 - 1_I4P
         v = lo(2) + real(k, R8P) * ((hi(2) - lo(2)) / real(self%samples2 - 1_I4P, R8P))
         call append_text(buffer, used, exact_real(u)//' '//exact_real(v)//new_line('a'))
      enddo
      call append_text(buffer, used, new_line('a'))
   enddo
   rows = buffer(1:used)
   grid_rows = self%isosamples
   endsubroutine function_rows


   subroutine surface_range(axis, lo, hi, self, uv_given, uv_inline)
   !< The sampling range of a splot function along x (`axis` 1) or y (2): the plot's inline range, else the set one,
   !< else the data so far, else [-10:10], as gnuplot.
   class(script_state),           intent(inout) :: self
   logical, intent(inout) :: uv_given(2, 2)
   real(R8P), intent(inout) :: uv_inline(2, 2)
   integer(I4P), intent(in)  :: axis !< 1 x, 2 y.
   real(R8P),    intent(out) :: lo   !< Start.
   real(R8P),    intent(out) :: hi   !< End.
   real(R8P)                 :: x0(2), x1(2), y0(2), y1(2) !< Data extent.
   logical                   :: found(2), xfound(2)        !< Any data.

   if (self%parametric) then
      ! the u and v ranges of the parametric surfaces: the plot's inline [u] [v], else the set ones
      lo = self%uv_range(1, axis)
      hi = self%uv_range(2, axis)
      if (uv_given(1, axis)) lo = uv_inline(1, axis)
      if (uv_given(2, axis)) hi = uv_inline(2, axis)
      return
   endif
   associate(panel => self%figure%panels(self%figure%current))
      call panel%axes_extent(x0, x1, y0, y1, found, xfound)
      lo = -10.0_R8P
      hi = 10.0_R8P
      if (axis == 1_I4P) then
         if (xfound(1)) then
            lo = x0(1)
            hi = x1(1)
         endif
         if (panel%xaxis%min_fixed) lo = panel%xaxis%min_user
         if (panel%xaxis%max_fixed) hi = panel%xaxis%max_user
         if (panel%xaxis%plot_min_fixed) lo = panel%xaxis%plot_min
         if (panel%xaxis%plot_max_fixed) hi = panel%xaxis%plot_max
      else
         if (found(1)) then
            lo = y0(1)
            hi = y1(1)
         endif
         if (panel%yaxis%min_fixed) lo = panel%yaxis%min_user
         if (panel%yaxis%max_fixed) hi = panel%yaxis%max_user
         if (panel%yaxis%plot_min_fixed) lo = panel%yaxis%plot_min
         if (panel%yaxis%plot_max_fixed) hi = panel%yaxis%plot_max
      endif
   endassociate
   endsubroutine surface_range


   subroutine scan_numbers(rows, marks)
   !< One data column: x the point number within its scan, y the scan number within its dataset (gnuplot's).
   real(R8P),    intent(inout) :: rows(:,:) !< Rows, x and y set.
   integer(I4P), intent(in)    :: marks(:)  !< Dataset of each row, -1 at the breaks.
   integer(I4P) :: r    !< Row.
   integer(I4P) :: p    !< Point within the scan.
   integer(I4P) :: sc   !< Scan within the dataset.
   integer(I4P) :: last !< Dataset of the last point.

   p = 0_I4P
   sc = 0_I4P
   last = -2_I4P
   do r = 1_I4P, size(rows, 1, kind=I4P)
      if (marks(r) < 0_I4P) then
         sc = sc + 1_I4P
         p = 0_I4P
         cycle
      endif
      if (marks(r) /= last) then
         sc = 0_I4P
         p = 0_I4P
         last = marks(r)
      endif
      rows(r, 1) = real(p, R8P)
      rows(r, 2) = real(sc, R8P)
      p = p + 1_I4P
   enddo
   endsubroutine scan_numbers


   subroutine iteration_start(i, iomsg, iostat, item_start, levels, self, skip_item, tokens)
   !< The `for [...]` clauses before the item at `i`: their values, the loop variables set to the first ones, `i` the
   !< first token of the item. No value in a clause: `skip_item`.
   integer(I4P), intent(inout) :: i
   character(len=:), allocatable, intent(inout) :: iomsg
   integer(I4P),                  intent(inout) :: iostat
   integer(I4P), intent(inout) :: item_start
   type(loop_level), allocatable, intent(inout) :: levels(:)
   class(script_state),           intent(inout) :: self
   logical, intent(inout) :: skip_item
   type(token_object),            intent(in)    :: tokens(:)
   type(loop_level), allocatable :: grown(:) !< Levels, one more.
   type(loop_level)              :: level    !< New level.
   integer(I4P)                  :: n        !< Levels.
   integer(I4P)                  :: k        !< Counter.

   skip_item = .false.
   do while (i < size(tokens, kind=I4P))
      if (tokens(i)%kind /= TOKEN_WORD) exit
      if (tokens(i)%text /= 'for') exit
      if (tokens(i + 1_I4P)%kind /= TOKEN_RANGE) exit
      ! bounds depending on an outer variable (gnuplot's for [k=i:i]): evaluated again each time it moves
      level%dependent = .false.
      do k = 1_I4P, size(levels, kind=I4P)
         if (mentions(tokens(i + 1_I4P)%text, levels(k)%name)) level%dependent = .true.
      enddo
      ! gnuplot `for [i=A:*]`, an unbounded iteration of a data item: up to FOREVER values, ended by the first
      ! item without a valid point
      level%forever = .false.
      block
         character(len=:), allocatable :: parts(:) !< Range ends.
         character(len=:), allocatable :: clause   !< Clause, `*` replaced.
         integer(I4P)                  :: e        !< `=`.

         clause = tokens(i + 1_I4P)%text
         e = index(clause, '=', kind=I4P)
         if (e > 0_I4P .and. index(clause, ' in ') == 0) then
            call split_range(clause(e + 1_I4P:), parts)
            if (size(parts) >= 2) then
               if (trim(adjustl(parts(2))) == '*' .and. trim(adjustl(parts(1))) /= '*') then
                  level%forever = .true.
                  clause = clause(1:e)//trim(parts(1))//':('//trim(parts(1))//')+'//int_str(int(FOREVER - 1, I8P))
                  if (size(parts) == 3) clause = clause//':'//trim(parts(3))
               endif
            endif
         endif
         call for_values(self, clause, level%name, level%values, level%words, iostat, iomsg)
         level%clause = clause
      endblock
      if (iostat /= 0_I4P) then
         iomsg = 'plot: for ['//tokens(i + 1_I4P)%text//']: '//iomsg
         return
      endif
      call self%symbols%save_variable(level%name, level%saved)
      level%pos = 1_I4P
      if (size(level%values) == 0) skip_item = .true.
      ! its first value now: an inner clause may depend on it
      if (size(level%values) > 0) call set_loop_variable(self, level%name, level%values(1)%text, level%words)
      n = size(levels, kind=I4P)
      allocate(grown(n + 1_I4P))
      do k = 1_I4P, n
         grown(k) = levels(k)
      enddo
      grown(n + 1_I4P) = level
      call move_alloc(grown, levels)
      i = i + 2_I4P
   enddo
   if (size(levels) == 0) return
   if (skip_item) then
      call iteration_end(levels, self)
      return
   endif
   if (i > size(tokens, kind=I4P)) then
      call fail('plot: for [...]: an item is expected', iostat, iomsg)
      return
   endif
   do k = 1_I4P, size(levels, kind=I4P)
      call set_loop_variable(self, levels(k)%name, levels(k)%values(1)%text, levels(k)%words)
   enddo
   item_start = i
   endsubroutine iteration_start


   function next_values(iomsg, iostat, levels, self) result(more)
   !< Advance the clauses to their next values, the last clause first; false when all are done.
   character(len=:), allocatable, intent(inout) :: iomsg
   integer(I4P),                  intent(inout) :: iostat
   type(loop_level), allocatable, intent(inout) :: levels(:)
   class(script_state),           intent(inout) :: self
   logical      :: more !< Values left.
   integer(I4P) :: k    !< Clause.
   integer(I4P) :: m    !< Inner clause.

   more = .false.
   k = size(levels, kind=I4P)
   do while (k >= 1_I4P)
      if (levels(k)%pos < size(levels(k)%values, kind=I4P)) then
         levels(k)%pos = levels(k)%pos + 1_I4P
         call set_loop_variable(self, levels(k)%name, levels(k)%values(levels(k)%pos)%text, levels(k)%words)
         ! the inner clauses from their first values, those depending on an outer variable evaluated again; an
         ! empty one moves this clause on
         more = .true.
         do m = k + 1_I4P, size(levels, kind=I4P)
            if (levels(m)%dependent) then
               call for_values(self, levels(m)%clause, levels(m)%name, levels(m)%values, levels(m)%words, iostat, &
                               iomsg)
               if (iostat /= 0_I4P) then
                  more = .false.
                  return
               endif
            endif
            levels(m)%pos = 1_I4P
            if (size(levels(m)%values) == 0) then
               more = .false.
               exit
            endif
            call set_loop_variable(self, levels(m)%name, levels(m)%values(1)%text, levels(m)%words)
         enddo
         if (more) return
         cycle
      endif
      levels(k)%pos = 1_I4P
      call set_loop_variable(self, levels(k)%name, levels(k)%values(1)%text, levels(k)%words)
      k = k - 1_I4P
   enddo
   endfunction next_values


   subroutine iteration_end(levels, self)
   !< Restore the loop variables (the innermost first) and forget the clauses.
   type(loop_level), allocatable, intent(inout) :: levels(:)
   class(script_state),           intent(inout) :: self
   integer(I4P) :: k !< Clause.

   do k = size(levels, kind=I4P), 1_I4P, -1_I4P
      call self%symbols%restore(levels(k)%saved)
   enddo
   deallocate(levels)
   allocate(levels(0))
   endsubroutine iteration_end


   function gauge_range(token, gauge_scale, iomsg, iostat) result(ok)
   !< The gauge scale of the range token `[A:B]`, both ends numbers; fails the plot if not.
   real(R8P),        allocatable, intent(inout) :: gauge_scale(:)
   character(len=:), allocatable, intent(inout) :: iomsg
   integer(I4P),                  intent(inout) :: iostat
   type(token_object), intent(in) :: token !< Range token.
   logical                        :: ok    !< Read.
   real(R8P)                      :: v(2)  !< Ends.
   integer(I4P)                   :: colon !< Separator position.

   ok = .false.
   colon = index(token%text, ':', kind=I4P)
   if (token%kind /= TOKEN_RANGE .or. colon == 0_I4P) then
      call fail('plot: gauge range needs [A:B], found "'//token%text//'"', iostat, iomsg)
      return
   endif
   if (.not. (to_number(trim(adjustl(token%text(1:colon - 1_I4P))), v(1)) .and. &
              to_number(trim(adjustl(token%text(colon + 1_I4P:))), v(2)))) then
      call fail('plot: gauge range needs two numbers [A:B], found "['//token%text//']"', iostat, iomsg)
      return
   endif
   if (v(1) == v(2)) then
      call fail('plot: the gauge range ends must differ', iostat, iomsg)
      return
   endif
   gauge_scale = v
   ok = .true.
   endfunction gauge_range


   function label_option(i, iomsg, iostat, label_opts, line, rotate_var, self, single_offset, tokens) result(ok)
   !< The label option at `tokens(i)` into `label_opts`, leaving `i` on its last token; fails the plot if malformed.
   integer(I4P), intent(inout) :: i
   character(len=:), allocatable, intent(inout) :: iomsg
   integer(I4P),                  intent(inout) :: iostat
   character(len=:), allocatable, intent(inout) :: label_opts
   type(line_style_object), intent(inout) :: line
   logical, intent(inout) :: rotate_var
   class(script_state),           intent(inout) :: self
   logical, intent(inout) :: single_offset
   type(token_object),            intent(in)    :: tokens(:)
   logical :: ok !< Parsed.

   ok = .false.
   select case (tokens(i)%text)
   case ('rotate')
      ! `rotate variable`: each label by the angle of its fourth using field, as gnuplot
      if (i < size(tokens, kind=I4P)) then
         if (keyword(tokens(i + 1_I4P)%text, 'variable', 3_I4P)) then
            i = i + 1_I4P
            rotate_var = .true.
            ok = .true.
            return
         endif
      endif
      if (i + 2_I4P > size(tokens, kind=I4P)) then
         call fail('plot: labels rotate by A expected', iostat, iomsg)
         return
      endif
      label_opts = label_opts//' rotate '//tokens(i + 1_I4P)%text//' '//tokens(i + 2_I4P)%text
      i = i + 2_I4P
   case ('offset')
      if (i < size(tokens, kind=I4P)) then
         if (keyword(tokens(i + 1_I4P)%text, 'character', 4_I4P)) i = i + 1_I4P
      endif
      if (i + 1_I4P > size(tokens, kind=I4P)) then
         call fail('plot: labels offset X,Y expected', iostat, iomsg)
         return
      endif
      ! `offset X` alone: Y 0, as gnuplot
      single_offset = .true.
      if (i + 3_I4P <= size(tokens, kind=I4P)) single_offset = tokens(i + 2_I4P)%kind /= TOKEN_COMMA
      if (single_offset) then
         label_opts = label_opts//' offset '//tokens(i + 1_I4P)%text//',0'
         i = i + 1_I4P
      else
         label_opts = label_opts//' offset '//tokens(i + 1_I4P)%text//','//tokens(i + 3_I4P)%text
         i = i + 3_I4P
      endif
   case ('tc', 'textcolor')
      block
         logical :: rgb !< `rgb` given.

         rgb = .false.
         if (i < size(tokens, kind=I4P)) then
            if (tokens(i + 1_I4P)%text == 'rgb') then
               i = i + 1_I4P
               rgb = .true.
            endif
         endif
         ! `tc [rgb] variable`: each label in the color of the last using column, as lc variable (gnuplot)
         if (i < size(tokens, kind=I4P)) then
            if (tokens(i + 1_I4P)%kind == TOKEN_WORD .and. keyword(tokens(i + 1_I4P)%text, 'variable', 3_I4P)) then
               i = i + 1_I4P
               line%lc = trim(merge(LC_RGB_VARIABLE, LC_VARIABLE, rgb))
               ok = .true.
               return
            endif
            ! `tc palette [z]`: each label in the palette color of the last using column
            if (tokens(i + 1_I4P)%kind == TOKEN_WORD .and. keyword(tokens(i + 1_I4P)%text, 'palette', 3_I4P) .and. &
                .not. rgb) then
               i = i + 1_I4P
               if (i < size(tokens, kind=I4P)) then
                  if (tokens(i + 1_I4P)%text == 'z') i = i + 1_I4P
               endif
               line%lc = trim(LC_PALETTE_Z)
               ok = .true.
               return
            endif
         endif
      endblock
      if (i >= size(tokens, kind=I4P)) then
         call fail('plot: labels tc "color" expected', iostat, iomsg)
         return
      endif
      if (tokens(i + 1_I4P)%kind /= TOKEN_STRING) then
         call fail('plot: labels tc "color" expected', iostat, iomsg)
         return
      endif
      label_opts = label_opts//' tc "'//tokens(i + 1_I4P)%text//'"'
      i = i + 1_I4P
   case ('boxed')
      ! in text box style 0, or `bs N`: drawn when the style is opaque or has a border (gnuplot's svg)
      block
         integer(I4P) :: bs !< Text box style.

         bs = 0_I4P
         if (i < size(tokens, kind=I4P)) then
            if (tokens(i + 1_I4P)%text == 'bs') then
               i = i + 1_I4P
               if (.not. next_integer(tokens, i, bs, iostat, iomsg, self%symbols, host=self)) return
               if (bs < 0_I4P .or. bs > size(self%textbox_drawn, kind=I4P) - 1_I4P) then
                  call fail('plot: labels boxed bs N: N from 0 to '// &
                            int_str(int(size(self%textbox_drawn) - 1, I8P)), iostat, iomsg)
                  return
               endif
            endif
         endif
         if (self%textbox_drawn(bs)) label_opts = label_opts//' boxed'
      endblock
   case default
      label_opts = label_opts//' '//tokens(i)%text
   endselect
   ok = .true.
   endfunction label_option


   subroutine fill_last(cfill, fill_rgb, self, with)
   !< The fill color of the item (`fc`) on its series; a filledcurves fill border where gnuplot 6.0 draws it: around
   !< the key sample, and along a closed curve.
   logical, intent(inout) :: cfill
   character(len=:), allocatable, intent(inout) :: fill_rgb
   class(script_state),           intent(inout) :: self
   character(len=:), allocatable, intent(inout) :: with
   associate(panel => self%figure%panels(self%figure%current))
      if (with == 'filledcurves') panel%series(size(panel%series))%fill_edges = 1_I4P
      ! `with contourfill`: out of the contours (gnuplot's opt_out_of_contours)
      if (cfill) then
         panel%series(size(panel%series))%contourfill = .true.
         panel%series(size(panel%series))%no_contours = .true.
      endif
      if (allocated(fill_rgb)) then
         panel%series(size(panel%series))%style%fill_rgb = fill_rgb
         ! the item's border in its fill color too, unless `fs border lc` gives one (gnuplot 6.0: fc over lc)
         if (.not. allocated(panel%series(size(panel%series))%style%border_color)) then
            panel%series(size(panel%series))%style%border_color = fill_rgb
         elseif (len(panel%series(size(panel%series))%style%border_color) == 0) then
            panel%series(size(panel%series))%style%border_color = fill_rgb
         endif
      endif
   endassociate
   endsubroutine fill_last


   pure function third_field(text) result(field)
   !< The third field of a `using` specification (fields apart at the `:` outside parentheses and quotes).
   character(len=*), intent(in)  :: text  !< Specification.
   character(len=:), allocatable :: field !< Third field, trimmed.
   character(len=1)              :: quote !< Open quote, blank if none.
   integer(I4P)                  :: depth !< Parenthesis depth.
   integer(I4P)                  :: f     !< Field counter.
   integer(I4P)                  :: start !< Field start.
   integer(I4P)                  :: c     !< Character counter.

   field = ''
   quote = ' '
   depth = 0_I4P
   f = 1_I4P
   start = 1_I4P
   do c = 1_I4P, len(text, kind=I4P)
      if (quote /= ' ') then
         if (text(c:c) == quote) quote = ' '
      elseif (text(c:c) == '"' .or. text(c:c) == "'") then
         quote = text(c:c)
      elseif (text(c:c) == '(') then
         depth = depth + 1_I4P
      elseif (text(c:c) == ')') then
         depth = depth - 1_I4P
      elseif (text(c:c) == ':' .and. depth == 0_I4P) then
         if (f == 3_I4P) then
            field = trim(adjustl(text(start:c - 1_I4P)))
            return
         endif
         f = f + 1_I4P
         start = c + 1_I4P
      endif
   enddo
   if (f == 3_I4P) field = trim(adjustl(text(start:)))
   endfunction third_field


   subroutine arrow_styles_last(arrow_tags, arrow_z, self)
   !< `arrowstyle variable` of the vectors or arrows just added: each arrow the heads, fill, head size, width and
   !< color of the arrow style its column names (`set style arrow N`), a style of `lc palette z` the palette color
   !< of its z column; a style not defined leaves the arrow the item's own, as the key sample.
   real(R8P),        allocatable, intent(inout) :: arrow_tags(:)
   real(R8P),        allocatable, intent(inout) :: arrow_z(:)
   class(script_state),           intent(inout) :: self
   integer(I4P) :: last  !< Series just added.
   integer(I4P) :: k     !< Arrow counter.
   integer(I4P) :: j     !< Style counter.
   integer(I4P) :: n     !< Arrows.
   logical      :: paint !< A style of lc palette z.

   associate(panel => self%figure%panels(self%figure%current))
      last = size(panel%series, kind=I4P)
      associate(series => panel%series(last))
         n = size(series%x, kind=I4P)
         if (size(arrow_tags) /= n) return
         allocate(series%arrow_heads(n), series%arrow_filled(n), series%arrow_widths(n), series%arrow_sizes(2, n), &
                  series%arrow_systems(n), series%colors(n))
         allocate(series%zvalues(n))
         series%zvalues = ieee_value(1.0_R8P, ieee_quiet_nan)
         paint = .false.
         do k = 1_I4P, n
            series%arrow_heads(k) = series%head
            series%arrow_filled(k) = series%head_filled
            series%arrow_widths(k) = series%style%linewidth
            series%arrow_sizes(:, k) = series%head_size
            series%arrow_systems(k) = series%head_system
            series%colors(k) = series%style%color
            if (.not. allocated(self%arrow_styles) .or. .not. ieee_is_finite(arrow_tags(k))) cycle
            do j = 1_I4P, size(self%arrow_styles, kind=I4P)
               if (real(self%arrow_styles(j)%tag, R8P) /= arrow_tags(k)) cycle
               associate(style => self%arrow_styles(j))
                  series%arrow_heads(k) = style%head
                  series%arrow_filled(k) = any(trim(style%fill) == ['filled  ', 'noborder'])
                  series%arrow_widths(k) = style%lw
                  series%arrow_sizes(:, k) = 0.0_R8P
                  if (style%length > 0.0_R8P) then
                     series%arrow_sizes(:, k) = [style%length, style%angle]
                     series%arrow_systems(k) = style%length_system
                  endif
                  if (allocated(style%color)) then
                     if (style%color == LC_PALETTE_Z) then
                        series%zvalues(k) = arrow_z(k)
                        paint = .true.
                     elseif (len(style%color) > 0 .and. style%color(1:1) /= '*') then
                        series%colors(k) = style%color
                     endif
                  endif
               endassociate
               exit
            enddo
         enddo
         ! the arrows of palette colors colored with the color axis (the others keep theirs)
         if (paint) then
            series%palette_mode = 1_I4P
         else
            deallocate(series%zvalues)
         endif
      endassociate
   endassociate
   endsubroutine arrow_styles_last


   function arrow_word(word, with) result(yes)
   !< Whether `word` is an arrow option of an item drawn with vectors or arrows.
   character(len=:), allocatable, intent(inout) :: with
   character(len=*), intent(in) :: word !< Option.
   logical                      :: yes  !< An arrow option.

   yes = .false.
   if (.not. allocated(with)) return
   if (.not. (with == 'vectors' .or. with == 'arrows')) return
   yes = is_word(word, 'head heads nohead backhead filled empty nofilled noborder fixed size as') .or. &
         keyword(word, 'arrowstyle', 6_I4P)
   endfunction arrow_word


   subroutine head_last(item_head, item_head_fixed, item_head_system, self)
   !< The head size of the vectors or arrows just added (`size L,A`).
   real(R8P), intent(inout) :: item_head(2)
   logical, intent(inout) :: item_head_fixed
   character(len=9), intent(inout) :: item_head_system
   class(script_state),           intent(inout) :: self
   associate(panel => self%figure%panels(self%figure%current))
      associate(last => panel%series(size(panel%series)))
         last%head_size = item_head
         last%head_system = item_head_system
         last%head_fixed = item_head_fixed
      endassociate
   endassociate
   endsubroutine head_last


   function head_size_option(i, iomsg, iostat, item_head, item_head_system, self, tokens) result(ok)
   !< `size [first|graph|screen|character] L,A[,B]` of vectors and arrows (token `i` is `size`): the head length in
   !< the system (x axis values by default) and its angle [deg]; the back angle B is read and ignored.
   integer(I4P), intent(inout) :: i
   character(len=:), allocatable, intent(inout) :: iomsg
   integer(I4P),                  intent(inout) :: iostat
   real(R8P), intent(inout) :: item_head(2)
   character(len=9), intent(inout) :: item_head_system
   class(script_state),           intent(inout) :: self
   type(token_object),            intent(in)    :: tokens(:)
   logical                       :: ok    !< Success.
   real(R8P)                     :: v     !< Number.
   integer(I4P)                  :: k     !< Number counter.
   character(len=:), allocatable :: piece !< Number text.

   ok = .false.
   item_head_system = 'first'
   if (i < size(tokens, kind=I4P)) then
      if (is_word(tokens(i + 1_I4P)%text, 'first graph screen character')) then
         i = i + 1_I4P
         item_head_system = tokens(i)%text
      endif
   endif
   do k = 1_I4P, 3_I4P
      if (k > 1_I4P) then
         ! a comma, then a number: the next value (not the next item)
         if (i + 1_I4P >= size(tokens, kind=I4P)) exit
         if (tokens(i + 1_I4P)%kind /= TOKEN_COMMA) exit
         if (tokens(i + 2_I4P)%kind /= TOKEN_WORD) exit
         if (verify(tokens(i + 2_I4P)%text(1:1), '0123456789.+-') /= 0) exit
         i = i + 1_I4P
      endif
      if (i >= size(tokens, kind=I4P)) then
         call fail('plot: size [first|graph|screen|character] LENGTH,ANGLE expected', iostat, iomsg)
         return
      endif
      i = i + 1_I4P
      piece = tokens(i)%text
      call self%symbols%constant(piece, v, iostat, iomsg, degrees=self%figure%panels(self%figure%current)%degrees, host=self)
      if (iostat /= 0_I4P) then
         iomsg = 'plot: size: '//iomsg
         return
      endif
      if (k == 1_I4P) item_head(1) = abs(v)
      if (k == 2_I4P) item_head(2) = v
   enddo
   if (item_head(2) == 0.0_R8P) item_head(2) = 15.0_R8P
   ok = .true.
   endfunction head_size_option


   subroutine color_last(point_colors, self)
   !< `lc variable` of circles, ellipses, boxes and candlesticks: each shape in its point's color, the key sample in
   !< the first one's
   !< (gnuplot).
   character(len=24), allocatable, intent(inout) :: point_colors(:)
   class(script_state),           intent(inout) :: self
   associate(panel => self%figure%panels(self%figure%current))
      associate(last => panel%series(size(panel%series)))
         if (allocated(last%vertex_rows)) then
            ! sectors: each vertex in its row's color (separators blank)
            if (size(last%vertex_rows) == size(last%x)) then
               block
                  integer(I4P) :: k !< Vertex counter.

                  if (allocated(last%colors)) deallocate(last%colors)
                  allocate(character(len=len(point_colors)) :: last%colors(size(last%x)))
                  do k = 1_I4P, size(last%x, kind=I4P)
                     last%colors(k) = ''
                     if (last%vertex_rows(k) > 0_I4P .and. last%vertex_rows(k) <= size(point_colors, kind=I4P)) &
                        last%colors(k) = point_colors(last%vertex_rows(k))
                  enddo
                  if (size(point_colors) > 0) last%style%color = trim(point_colors(1))
               endblock
            endif
            return
         endif
         if (size(point_colors) /= size(last%x)) return
         last%colors = point_colors
         if (size(point_colors) > 0) last%style%color = trim(point_colors(1))
         ! a histogram rebuilds its colors at every layout: its own kept apart
         if (last%style%with == WITH_HISTOGRAMS) last%own_colors = point_colors
      endassociate
   endassociate
   endsubroutine color_last


   function title_place(i, iomsg, iostat, title_at, title_justify, title_xy, tokens) result(ok)
   !< The place after `title ... at` (token `i` is `at`): `beginning`, `end`, or `X,Y` in screen coordinates (an
   !< optional `screen` before each), as gnuplot.
   integer(I4P), intent(inout) :: i
   character(len=:), allocatable, intent(inout) :: iomsg
   integer(I4P),                  intent(inout) :: iostat
   integer(I4P), intent(inout) :: title_at
   integer(I4P), intent(inout) :: title_justify
   real(R8P), intent(inout) :: title_xy(2)
   type(token_object),            intent(in)    :: tokens(:)
   logical      :: ok !< Success.
   integer(I4P) :: c  !< Coordinate.
   real(R8P)    :: v  !< Value.

   ok = .false.
   if (i >= size(tokens, kind=I4P)) then
      call fail('plot: title at: beginning, end or X,Y expected', iostat, iomsg)
      return
   endif
   if (keyword(tokens(i + 1_I4P)%text, 'beginning', 3_I4P) .or. tokens(i + 1_I4P)%text == 'end') then
      i = i + 1_I4P
      title_at = merge(2_I4P, 1_I4P, tokens(i)%text == 'end')
      ! gnuplot's justification of that title: left or right
      if (i < size(tokens, kind=I4P)) then
         select case (tokens(i + 1_I4P)%text)
         case ('left')
            i = i + 1_I4P
            title_justify = 1_I4P
         case ('right')
            i = i + 1_I4P
            title_justify = 2_I4P
         endselect
      endif
   else
      ! screen coordinates (3), or graph ones (4): one system for both
      title_at = 3_I4P
      do c = 1_I4P, 2_I4P
         if (c == 2_I4P) then
            if (i + 1_I4P > size(tokens, kind=I4P)) exit
            if (tokens(i + 1_I4P)%kind /= TOKEN_COMMA) then
               call fail('plot: title at X,Y expected', iostat, iomsg)
               return
            endif
            i = i + 1_I4P
         endif
         if (i < size(tokens, kind=I4P)) then
            if (tokens(i + 1_I4P)%text == 'screen') then
               i = i + 1_I4P
               if (c == 2_I4P .and. title_at == 4_I4P) then
                  call fail('plot: title at: X and Y in one system (screen or graph)', iostat, iomsg)
                  return
               endif
            elseif (tokens(i + 1_I4P)%text == 'graph') then
               i = i + 1_I4P
               if (c == 2_I4P .and. title_at == 3_I4P) then
                  call fail('plot: title at: X and Y in one system (screen or graph)', iostat, iomsg)
                  return
               endif
               title_at = 4_I4P
            endif
         endif
         if (.not. next_real(tokens, i, v, iostat, iomsg)) then
            iomsg = 'plot: title at: '//iomsg
            return
         endif
         title_xy(c) = v
      enddo
   endif
   ok = .true.
   endfunction title_place


   subroutine paint_last(line, palette_lc, self, zcolors)
   !< Color the series just added from the palette (`lc palette`, marker `palette_lc`): its `z` values (a point of
   !< undefined value not drawn, as gnuplot), the color axis value or the fraction of `line%palette`.
   type(line_style_object),       intent(inout) :: line
   character(len=:), allocatable, intent(in)    :: palette_lc
   class(script_state),           intent(inout) :: self
   real(R8P),        allocatable, intent(inout) :: zcolors(:)
   integer(I4P) :: last !< Series just added.

   associate(panel => self%figure%panels(self%figure%current))
      last = size(panel%series, kind=I4P)
      select case (palette_lc)
      case (LC_PALETTE_Z)
         panel%series(last)%palette_mode = 1_I4P
         panel%series(last)%zvalues = zcolors
         ! sectors: each vertex the value of its row (separators undefined)
         if (allocated(panel%series(last)%vertex_rows)) then
            if (size(panel%series(last)%vertex_rows) == size(panel%series(last)%x)) &
               panel%series(last)%zvalues = sector_values(zcolors, panel%series(last)%vertex_rows)
         endif
         if (allocated(line%colormap)) then
            ! a named colormap: a copy in the panel, the series pointing at it
            block
               integer(I4P) :: k !< Colormap counter.

               k = colormap_index(self, line%colormap)
               if (.not. allocated(panel%colormaps)) allocate(panel%colormaps(0))
               panel%colormaps = [panel%colormaps, self%colormaps(k)]
               panel%series(last)%colormap = size(panel%colormaps, kind=I4P)
            endblock
         endif
      case (LC_PALETTE_CB)
         panel%series(last)%palette_mode = 2_I4P
         panel%series(last)%palette_value = line%palette
      case default
         panel%series(last)%palette_mode = 3_I4P
         panel%series(last)%palette_value = line%palette
      endselect
   endassociate
   endsubroutine paint_last


   subroutine variable_colors(c, rgb, point_colors, self)
   !< The colors of the points from their color column `c`, gnuplot `lc variable`: the linetype color of each
   !< number (`set colorsequence`), or with `rgb` the color 0xAARRGGBB (AA the transparency, 0 opaque, as gnuplot);
   !< an undefined value takes linetype 1.
   !< The linetype colors go to default_color as the component itself, never through an associate name: they are
   !< unallocated by default (gnuplot's), and an associate selector must be allocated (nvfortran -O0 faults on it).
   character(len=24), allocatable, intent(inout) :: point_colors(:)
   class(script_state),           intent(inout) :: self
   real(R8P), intent(in)       :: c(:)  !< Color column.
   logical,   intent(in)       :: rgb   !< `lc rgb variable`.
   character(len=*), parameter :: HEX = '0123456789abcdef' !< Hexadecimal digits.
   integer(I8P)                :: code  !< 24-bit color.
   integer(I4P)                :: k     !< Point counter.
   integer(I4P)                :: d     !< Digit counter.
   integer(I4P)                :: digit !< Hexadecimal digit.

   if (allocated(point_colors)) deallocate(point_colors)
   allocate(point_colors(size(c)))
   do k = 1_I4P, size(c, kind=I4P)
      if (.not. ieee_is_finite(c(k))) then
         point_colors(k) = default_color(1_I4P, self%figure%panels(self%figure%current)%linecolors)
      elseif (rgb) then
         ! 0xAARRGGBB: a transparency AA (0 opaque) is the SVG opacity 255 - AA, #rrggbbaa
         code = iand(int(c(k), I8P), int(z'FFFFFF', I8P))
         point_colors(k) = '#'
         do d = 5_I4P, 0_I4P, -1_I4P
            digit = int(iand(ishft(code, -4_I4P * d), 15_I8P), I4P)
            point_colors(k)(7 - d:7 - d) = HEX(digit + 1:digit + 1)
         enddo
         code = 255_I8P - iand(ishft(int(c(k), I8P), -24_I4P), 255_I8P)
         if (code < 255_I8P .and. len(point_colors) >= 9) &
            point_colors(k)(8:9) = HEX(code / 16_I8P + 1_I8P:code / 16_I8P + 1_I8P)// &
                                   HEX(mod(code, 16_I8P) + 1_I8P:mod(code, 16_I8P) + 1_I8P)
      elseif (int(c(k), I4P) == 0_I4P) then
         ! linetype 0: gnuplot's gray
         point_colors(k) = '#808080'
      else
         point_colors(k) = default_color(int(c(k), I4P), self%figure%panels(self%figure%current)%linecolors)
      endif
   enddo
   endsubroutine variable_colors


   subroutine curve_filter(x, y, axes, band_low, band_smooth, bandwidth, filter, iomsg, iostat, self, values)
   !< The curve smoothing of the item (csplines, acsplines, bezier, sbezier, kdensity) into (x, y): `set samples`
   !< points, over the x range (fixed, inline, else the data's), acsplines weighted by a third column (1 without).
   !< `x` and `y` are the host's, passed: by host association, nvfortran 26.9 lost their new size in `plot_items`
   !< once a plot command has two items (szaghi/foresight#3).
   character(len=:), allocatable, intent(inout) :: axes
   real(R8P),        allocatable, intent(inout) :: band_low(:)
   logical, intent(inout) :: band_smooth
   real(R8P), intent(inout) :: bandwidth
   character(len=:), allocatable, intent(inout) :: filter
   character(len=:), allocatable, intent(inout) :: iomsg
   integer(I4P),                  intent(inout) :: iostat
   class(script_state),           intent(inout) :: self
   real(R8P),        allocatable, intent(inout) :: values(:,:)
   real(R8P), allocatable, intent(inout) :: x(:) !< Abscissae: the samples.
   real(R8P), allocatable, intent(inout) :: y(:) !< Ordinates: the smoothed curve.
   real(R8P), allocatable        :: weights(:) !< acsplines weights.
   character(len=:), allocatable :: problem    !< Smoothing problem.
   real(R8P)                     :: lo         !< Smallest abscissa sampled.
   real(R8P)                     :: hi         !< Largest abscissa sampled.
   logical,   allocatable        :: finite(:)  !< Finite abscissae.

   if (size(values, 2) >= 3 .and. filter == 'acsplines') then
      weights = values(:, 3)
   else
      allocate(weights(size(values, 1)))
      weights = 1.0_R8P
   endif
   finite = ieee_is_finite(values(:, 1))
   if (.not. any(finite)) then
      call fail('plot: smooth '//filter//': no points', iostat, iomsg)
      return
   endif
   associate(panel => self%figure%panels(self%figure%current))
      if (axes(1:2) == 'x2') then
         call panel%x2axis%range_of(minval(values(:, 1), mask=finite), maxval(values(:, 1), mask=finite), .true., &
                                    lo, hi)
      else
         call panel%xaxis%range_of(minval(values(:, 1), mask=finite), maxval(values(:, 1), mask=finite), .true., &
                                   lo, hi)
      endif
      call smooth_curve(filter, values(:, 1), values(:, 2), weights, self%samples, lo, hi, bandwidth, &
                        merge(panel%x2axis%log, panel%xaxis%log, axes(1:2) == 'x2'), &
                        merge(panel%y2axis%log, panel%yaxis%log, axes(3:4) == 'y2'), x, y, problem)
      if (allocated(band_low)) deallocate(band_low)
      if (band_smooth .and. len(problem) == 0 .and. size(values, 2) >= 3) then
         ! the second curve of the band, on the same samples
         block
            real(R8P), allocatable :: x2(:) !< Its abscissae (those of the first).

            call smooth_curve(filter, values(:, 1), values(:, 3), weights, self%samples, lo, hi, bandwidth, &
                              merge(panel%x2axis%log, panel%xaxis%log, axes(1:2) == 'x2'), &
                              merge(panel%y2axis%log, panel%yaxis%log, axes(3:4) == 'y2'), x2, band_low, problem)
            if (size(band_low) /= size(y)) deallocate(band_low)
         endblock
      endif
   endassociate
   if (len(problem) > 0) call fail('plot: smooth '//filter//': '//problem, iostat, iomsg)
   endsubroutine curve_filter


   subroutine surface_grid(fs, lcz, line, self, surface_item, values, filtered, with, xlabels)
   !< gnuplot's `with surface` in polar mode (grid_polar_data, plot_polar_grid): the points theta:r:z weighted onto
   !< the polar grid of `set polar grid` (every point on every cell centre: qnorm 1/d^q, or a kernel of d/scale:
   !< gauss, cauchy, exp, box; a weighted mean, or the sum with kdensity), r from 0 to the largest r (a quarter of a
   !< segment more when autoscaled); each cell, clipped to the r range and the theta wedge of the grid, a polygon of
   !< its 4 corners in the palette color of its value, filled, unbordered: the item becomes polygons with lc palette.
   character(len=:), allocatable, intent(inout) :: fs
   logical, intent(inout) :: lcz
   type(line_style_object), intent(inout) :: line
   class(script_state),           intent(inout) :: self
   logical, intent(inout) :: surface_item
   real(R8P),                     intent(in)    :: values(:,:)
   real(R8P),        allocatable, intent(out)   :: filtered(:,:)
   character(len=:), allocatable, intent(inout) :: with
   character(len=:), allocatable, intent(inout) :: xlabels(:)
   real(R8P),    allocatable :: th(:)    !< Data theta [rad, in 0..2pi].
   real(R8P),    allocatable :: cells(:,:) !< Polygon rows: theta, r, z (5 per cell, the last undefined).
   logical,      allocatable :: used(:)  !< Data point with theta and r.
   real(R8P)                 :: to_rad   !< Radians per user angle unit.
   real(R8P)                 :: rlo, rhi !< Grid r range.
   real(R8P)                 :: dr, dt   !< Segment sizes [r, deg].
   real(R8P)                 :: t, r     !< Cell corner [deg, r].
   real(R8P)                 :: z, w     !< Weighted sum and weights.
   real(R8P)                 :: d        !< Distance of a point to a cell centre.
   real(R8P)                 :: dtheta   !< Angle between them [rad].
   real(R8P)                 :: wt       !< A kernel weight.
   real(R8P)                 :: cmin, cmax !< Radial clipping.
   real(R8P)                 :: tmin, tmax !< Angular clipping [deg].
   real(R8P)                 :: c(4)     !< Cell bounds: theta low, theta high, r low, r high.
   real(R8P)                 :: zlo, zhi !< Values of the whole grid.
   logical                   :: lo_in, hi_in !< Theta bounds within the wedge.
   integer(I4P)              :: i, j, k  !< Counters.
   integer(I4P)              :: m        !< Polygon rows.

   associate(panel => self%figure%panels(self%figure%current), grid => self%polar_grid)
      to_rad = merge(PI_SCRIPT / 180.0_R8P, 1.0_R8P, panel%degrees)
      allocate(th(size(values, 1)), used(size(values, 1)))
      used = ieee_is_finite(values(:, 1)) .and. ieee_is_finite(values(:, 2)) .and. ieee_is_finite(values(:, 3))
      ! theta in 0..2pi (gnuplot's store_polar_point)
      do i = 1_I4P, size(values, 1, kind=I4P)
         th(i) = 0.0_R8P
         if (.not. used(i)) cycle
         th(i) = values(i, 1) * to_rad
         if (th(i) >= -630.0_R8P) then
            do while (th(i) < 0.0_R8P)
               th(i) = th(i) + 2.0_R8P * PI_SCRIPT
            enddo
         endif
         if (th(i) <= 630.0_R8P) then
            do while (th(i) > 2.0_R8P * PI_SCRIPT)
               th(i) = th(i) - 2.0_R8P * PI_SCRIPT
            enddo
         endif
      enddo
      rlo = 0.0_R8P
      if (panel%raxis%log .and. panel%raxis%min_fixed) rlo = panel%raxis%min_user
      if (panel%raxis%max_fixed) then
         rhi = panel%raxis%max_user
      else
         rhi = -huge(1.0_R8P)
         if (any(used)) rhi = maxval(values(:, 2), mask=used)
         rhi = rhi + (rhi - rlo) / real(grid%r_segments, R8P) / 4.0_R8P
      endif
      dr = (rhi - rlo) / real(grid%r_segments, R8P)
      dt = 360.0_R8P / real(grid%theta_segments, R8P)
      ! clipping: the r range and the grid's r limits, the grid's theta wedge
      cmin = max(merge(panel%raxis%min_user, rlo, panel%raxis%min_fixed), grid%rmin)
      cmax = min(rhi, grid%rmax)
      tmin = grid%tmin
      tmax = grid%tmax
      if (tmax - tmin >= 360.0_R8P) then
         tmin = 0.0_R8P
         tmax = 360.0_R8P
      endif
      allocate(cells(5 * grid%theta_segments * grid%r_segments + 4, 3))
      cells = ieee_value(1.0_R8P, ieee_quiet_nan)
      m = 0_I4P
      zlo = huge(1.0_R8P)
      zhi = -huge(1.0_R8P)
      do i = 0_I4P, grid%r_segments - 1_I4P
         r = rlo + real(i, R8P) * dr
         do j = 0_I4P, grid%theta_segments - 1_I4P
            t = real(j, R8P) * dt
            z = 0.0_R8P
            w = 0.0_R8P
            do k = 1_I4P, size(values, 1, kind=I4P)
               if (.not. used(k)) cycle
               ! distance to the cell centre (gnuplot's polar_dist)
               dtheta = abs((t + 0.5_R8P * dt) * PI_SCRIPT / 180.0_R8P - th(k))
               if (dtheta > PI_SCRIPT) dtheta = 2.0_R8P * PI_SCRIPT - dtheta
               d = sqrt((r + 0.5_R8P * dr - values(k, 2) * cos(dtheta))**2 + (values(k, 2) * sin(dtheta))**2)
               if (grid%mode == 1_I4P) then
                  if (grid%norm_q > 1_I4P) d = d**grid%norm_q
                  if (d == 0.0_R8P) then
                     z = values(k, 3)
                     w = 1.0_R8P
                     exit
                  endif
                  z = z + values(k, 3) / d
                  w = w + 1.0_R8P / d
               else
                  d = d / grid%scale
                  select case (grid%mode)
                  case (2_I4P)
                     wt = exp(-d * d)
                  case (3_I4P)
                     wt = 1.0_R8P / (1.0_R8P + d * d)
                  case (4_I4P)
                     wt = exp(-d)
                  case default
                     wt = merge(1.0_R8P, 0.0_R8P, d < 1.0_R8P)
                  endselect
                  z = z + values(k, 3) * wt
                  w = w + wt
               endif
            enddo
            if (.not. grid%kdensity) then
               if (w > 0.0_R8P) then
                  z = z / w
               else
                  z = ieee_value(1.0_R8P, ieee_quiet_nan)
               endif
            endif
            ! every cell counts for the color range, clipped or not (gnuplot autoscales z on the whole grid)
            if (ieee_is_finite(z)) then
               zlo = min(zlo, z)
               zhi = max(zhi, z)
            endif
            c = [t, t + dt, r, r + dr]
            if (c(4) < cmin .or. c(3) > cmax) cycle
            c(3) = max(c(3), cmin)
            c(4) = min(c(4), cmax)
            lo_in = in_wedge(c(1), tmin, tmax)
            hi_in = in_wedge(c(2), tmin, tmax)
            if (lo_in) then
               if (.not. hi_in) c(2) = tmax
            elseif (hi_in) then
               c(1) = tmin
            else
               cycle
            endif
            cells(m + 1:m + 4, 1) = [c(1), c(2), c(2), c(1)] * (PI_SCRIPT / 180.0_R8P) / to_rad
            cells(m + 1:m + 4, 2) = [c(3), c(3), c(4), c(4)]
            cells(m + 1:m + 4, 3) = z
            m = m + 5_I4P
         enddo
      enddo
      ! two lone points, never drawn (a polygon needs 3): the whole grid's r end and z range for the autoscale, as
      ! gnuplot's (the r axis up to the grid, the colors of the whole grid)
      if (zlo <= zhi) then
         cells(m + 1, :) = [0.0_R8P, rhi, zlo]
         cells(m + 3, :) = [0.0_R8P, rhi, zhi]
         m = m + 4_I4P
      endif
   endassociate
   allocate(filtered(m, 3))
   filtered = cells(1:m, :)
   ! drawn as polygons in the palette colors of their value, filled solid and unbordered (gnuplot's quadrangles)
   with = 'polygons'
   surface_item = .true.
   lcz = .true.
   line%lc = LC_PALETTE_Z
   if (.not. allocated(fs)) fs = 'solid 1.0'
   fs = fs//' noborder'
   if (allocated(xlabels)) deallocate(xlabels)
   endsubroutine surface_grid


   subroutine zsort_filter(values, filtered, xlabels)
   !< gnuplot's zsort: the rows of each curve (a run of defined points) sorted by their z, the third column, stably
   !< (merge sort), the lowest first, then the z column dropped (`using x:y:z[:color]`).
   real(R8P),                     intent(in)    :: values(:,:)
   real(R8P),        allocatable, intent(out)   :: filtered(:,:)
   character(len=:), allocatable, intent(inout) :: xlabels(:)
   integer(I4P), allocatable :: order(:) !< Row order.
   integer(I4P), allocatable :: rest(:)  !< Columns kept.
   integer(I4P)              :: first    !< Run start.
   integer(I4P)              :: last     !< Run end.
   integer(I4P)              :: k        !< Counter.
   integer(I4P)              :: c        !< Column counter.
   integer(I4P)              :: n        !< Rows.
   integer(I4P)              :: ncols    !< Output columns.

   if (size(values, 2) < 3) then
      filtered = values
      return
   endif
   n = size(values, 1, kind=I4P)
   order = [(k, k = 1_I4P, n)]
   first = 1_I4P
   do while (first <= n)
      if (.not. (ieee_is_finite(values(first, 1)) .and. ieee_is_finite(values(first, 2)))) then
         first = first + 1_I4P
         cycle
      endif
      last = first
      do while (last < n)
         if (.not. (ieee_is_finite(values(last + 1, 1)) .and. ieee_is_finite(values(last + 1, 2)))) exit
         last = last + 1_I4P
      enddo
      ! stable O(N log N) merge sort of the run on z (an undefined z last)
      if (last > first) order(first:last) = first - 1_I4P + sorted(values(first:last, 3), nan_last=.true.)
      first = last + 1_I4P
   enddo
   rest = pack([(k, k = 1_I4P, size(values, 2, kind=I4P))], [(k /= 3_I4P, k = 1_I4P, size(values, 2, kind=I4P))])
   ncols = size(rest, kind=I4P)
   allocate(filtered(n, ncols))
   do c = 1_I4P, ncols
      do k = 1_I4P, n
         filtered(k, c) = values(order(k), rest(c))
      enddo
   enddo
   if (allocated(xlabels)) then
      if (size(xlabels) == n) then
         block
            character(len=len(xlabels)), allocatable :: xtmp(:) !< Reordered labels.

            allocate(xtmp(n))
            do k = 1_I4P, n
               xtmp(k) = xlabels(order(k))
            enddo
            xlabels = xtmp
         endblock
      endif
   endif
   endsubroutine zsort_filter


   subroutine hull_filter(hull, hull_expand, self, values, filtered, xlabels)
   !< gnuplot's hull filters of the item's points, right after they are read: `convexhull` or `concavehull` (its
   !< characteristic length the variable chi_length if positive, else `set chi_shape fraction` of the longest convex
   !< hull edge, the one used in GPVAL_CHI_LENGTH), then `expand D`; every column follows its point.
   integer(I4P), intent(inout) :: hull
   real(R8P), intent(inout) :: hull_expand
   class(script_state),           intent(inout) :: self
   real(R8P),                     intent(in)    :: values(:,:)
   real(R8P),        allocatable, intent(out)   :: filtered(:,:)
   character(len=:), allocatable, intent(inout) :: xlabels(:)
   integer(I4P), allocatable :: rows(:)   !< Rows of finite points.
   integer(I4P), allocatable :: rows2(:)  !< Mapped row indices.
   integer(I4P), allocatable :: idx(:)    !< Hull rows among them.
   integer(I4P), allocatable :: src(:)    !< Hull point of each expanded point.
   real(R8P),    allocatable :: kept(:,:) !< Finite points.
   real(R8P),    allocatable :: hull_v(:,:) !< Hull rows before expand.
   real(R8P),    allocatable :: ex(:)     !< Expanded abscissae.
   real(R8P),    allocatable :: ey(:)     !< Expanded ordinates.
   real(R8P)                 :: chi       !< Characteristic length given, 0 for none.
   real(R8P)                 :: chi_used  !< Characteristic length used.
   logical                   :: found     !< chi_length defined.
   logical                   :: is_int    !< chi_length an integer.
   integer(I4P)              :: r         !< Row.

   rows = pack([(r, r = 1_I4P, size(values, 1, kind=I4P))], ieee_is_finite(values(:, 1)) .and. &
               ieee_is_finite(values(:, 2)))
   kept = values(rows, :)
   if (hull == 1_I4P) then
      call convex_hull(kept(:, 1), kept(:, 2), idx)
   elseif (hull == 3_I4P) then
      ! the triangles, each closed, a blank line (an undefined point) after each
      call delaunay_triangles(kept(:, 1), kept(:, 2), idx)
      allocate(filtered(size(idx), size(kept, 2)))
      filtered = ieee_value(1.0_R8P, ieee_quiet_nan)
      do r = 1_I4P, size(idx, kind=I4P)
         if (idx(r) > 0_I4P) filtered(r, :) = kept(idx(r), :)
      enddo
      if (allocated(xlabels)) deallocate(xlabels)
      return
   else
      ! gnuplot reads chi_length only when it holds a real (an integer, `chi_length = 5`, is ignored)
      call self%symbols%value_of('chi_length', chi, found, is_int)
      if (.not. found .or. is_int) chi = 0.0_R8P
      if (.not. chi > 0.0_R8P) chi = 0.0_R8P
      call concave_hull(kept(:, 1), kept(:, 2), chi, self%chi_fraction, idx, chi_used)
      call self%symbols%set_value('GPVAL_CHI_LENGTH', chi_used, is_int=.false.)
   endif
   allocate(hull_v(size(idx), size(kept, 2)), rows2(size(idx)))
   do r = 1_I4P, size(idx, kind=I4P)
      hull_v(r, :) = kept(idx(r), :)
      rows2(r) = rows(idx(r))
   enddo
   call move_alloc(rows2, rows)
   if (hull_expand /= 0.0_R8P) then
      call expand_hull(hull_v(:, 1), hull_v(:, 2), hull_expand, ex, ey, src)
      allocate(filtered(size(src), size(hull_v, 2)), rows2(size(src)))
      do r = 1_I4P, size(src, kind=I4P)
         filtered(r, :) = hull_v(src(r), :)
         rows2(r) = rows(src(r))
      enddo
      filtered(:, 1) = ex
      filtered(:, 2) = ey
      call move_alloc(rows2, rows)
   else
      call move_alloc(hull_v, filtered)
   endif
   if (allocated(xlabels)) then
      if (size(xlabels) >= maxval([0_I4P, rows])) then
         block
            character(len=len(xlabels)), allocatable :: xtmp(:) !< Selected labels.

            allocate(xtmp(size(rows)))
            do r = 1_I4P, size(rows, kind=I4P)
               xtmp(r) = xlabels(rows(r))
            enddo
            xlabels = xtmp
         endblock
      endif
   endif
   endsubroutine hull_filter


   subroutine path_filter(axes, self, values, with, x, y)
   !< gnuplot's `smooth path` of the item into (x, y): a spline along each set of points in their order (path_spline),
   !< `set samples` points over a path, the path length scaled by the x and y ranges (set, else the data's), every
   !< set closed with filledcurves.
   character(len=:), allocatable, intent(inout) :: axes
   class(script_state),           intent(inout) :: self
   real(R8P),        allocatable, intent(inout) :: values(:,:)
   character(len=:), allocatable, intent(inout) :: with
   real(R8P),        allocatable, intent(inout) :: x(:)
   real(R8P),        allocatable, intent(inout) :: y(:)
   real(R8P)            :: span(2) !< x and y scales.
   logical, allocatable :: finite(:) !< Finite points.
   integer(I4P)         :: k       !< Axis counter.

   finite = ieee_is_finite(values(:, 1)) .and. ieee_is_finite(values(:, 2))
   span = 1.0_R8P
   associate(panel => self%figure%panels(self%figure%current))
      do k = 1_I4P, 2_I4P
         if (any(finite)) span(k) = maxval(values(:, k), mask=finite) - minval(values(:, k), mask=finite)
         ! a set range instead (no merge of axes: gfortran 16 frees their components twice)
         if (k == 1_I4P .and. axes(1:2) == 'x2') then
            if (panel%x2axis%min_fixed .and. panel%x2axis%max_fixed) &
               span(k) = panel%x2axis%max_user - panel%x2axis%min_user
         elseif (k == 1_I4P) then
            if (panel%xaxis%min_fixed .and. panel%xaxis%max_fixed) span(k) = panel%xaxis%max_user - panel%xaxis%min_user
         elseif (axes(3:4) == 'y2') then
            if (panel%y2axis%min_fixed .and. panel%y2axis%max_fixed) &
               span(k) = panel%y2axis%max_user - panel%y2axis%min_user
         else
            if (panel%yaxis%min_fixed .and. panel%yaxis%max_fixed) span(k) = panel%yaxis%max_user - panel%yaxis%min_user
         endif
      enddo
   endassociate
   call path_spline(values(:, 1), values(:, 2), self%samples, span(1), span(2), with == 'filledcurves', x, y)
   endsubroutine path_filter


   subroutine new_histogram(group_fs, i, iomsg, iostat, self, title, tokens)
   !< `newhistogram ["title"] [lt|linetype N] [fs|fillstyle FILL] [at X]` at token `i`, up to the next comma (`i` on
   !< it): the next histograms a new group, laid out after the previous one or from X, the title below the x axis,
   !< their default colors from linetype N, their fill FILL.
   character(len=:), allocatable, intent(inout) :: group_fs
   integer(I4P),                  intent(inout) :: i
   character(len=:), allocatable, intent(inout) :: iomsg
   integer(I4P),                  intent(inout) :: iostat
   class(script_state),           intent(inout) :: self
   character(len=:), allocatable, intent(inout) :: title
   type(token_object),            intent(in)    :: tokens(:)
   character(len=:), allocatable :: text  !< Group title.
   real(R8P), allocatable        :: start !< Group start.
   integer(I4P), allocatable     :: lt    !< First linetype.
   integer(I4P)                  :: n     !< Linetype read.
   real(R8P)                     :: v     !< Start read.

   text = ''
   if (allocated(group_fs)) deallocate(group_fs)
   i = i + 1_I4P
   if (i <= size(tokens, kind=I4P)) then
      if (tokens(i)%kind == TOKEN_STRING .or. (tokens(i)%kind == TOKEN_WORD .and. .not. &
          is_word(tokens(i)%text, 'lt linetype fs fillstyle at'))) then
         if (.not. string_expression(self, tokens, i, text, iostat, iomsg)) then
            iomsg = 'plot: newhistogram: '//iomsg
            return
         endif
         i = i + 1_I4P
      endif
   endif
   do while (i <= size(tokens, kind=I4P))
      if (tokens(i)%kind == TOKEN_COMMA) exit
      if (is_word(tokens(i)%text, 'lt linetype')) then
         if (.not. next_integer(tokens, i, n, iostat, iomsg, self%symbols, host=self)) return
         if (n < 1_I4P) then
            call fail('plot: newhistogram: the linetype starts at 1', iostat, iomsg)
            return
         endif
         lt = n
      elseif (is_word(tokens(i)%text, 'fs fillstyle')) then
         group_fs = ''
         do while (i < size(tokens, kind=I4P))
            if (tokens(i + 1_I4P)%kind == TOKEN_COMMA) exit
            if (is_word(tokens(i + 1_I4P)%text, 'lt linetype at')) exit
            i = i + 1_I4P
            group_fs = group_fs//' '//tokens(i)%text
         enddo
      elseif (tokens(i)%text == 'at') then
         if (.not. next_real(tokens, i, v, iostat, iomsg, self%symbols, host=self)) return
         start = v
      else
         call fail('plot: newhistogram: unsupported option "'//tokens(i)%text//'" ("title", lt N, fs FILL, at X)', &
                   iostat, iomsg)
         return
      endif
      i = i + 1_I4P
   enddo
   if (allocated(lt) .and. allocated(start)) then
      call self%figure%new_histogram(title=text, at=start, lt=lt)
   elseif (allocated(lt)) then
      call self%figure%new_histogram(title=text, lt=lt)
   elseif (allocated(start)) then
      call self%figure%new_histogram(title=text, at=start)
   else
      call self%figure%new_histogram(title=text)
   endif
   endsubroutine new_histogram


   subroutine sampling_range(text, k, iomsg, iostat, sample_names, sample_range, sample_set, sample_step, self)
   !< The `k`-th sampling range of an item, `[min:max]`, `[name=min:max]` or `[name=min:max:step]` (`text` without
   !< brackets); an empty or `*` end is not given.
   character(len=:), allocatable, intent(inout) :: iomsg
   integer(I4P),                  intent(inout) :: iostat
   character(len=32), intent(inout) :: sample_names(2)
   real(R8P), intent(inout) :: sample_range(2, 2)
   logical, intent(inout) :: sample_set(2, 2)
   real(R8P), intent(inout) :: sample_step(2)
   class(script_state),           intent(inout) :: self
   character(len=*), intent(in)  :: text  !< Range text.
   integer(I4P),     intent(in)  :: k     !< Range: 1 the first (u), 2 the second (v).
   character(len=:), allocatable :: body  !< Range without the variable name.
   character(len=:), allocatable :: rest  !< After the first colon.
   integer(I4P)                  :: colon !< Separator.
   integer(I4P)                  :: equal !< Variable name separator.
   real(R8P)                     :: v     !< Interval.

   body = text
   equal = index(text, '=', kind=I4P)
   colon = top_colon(text)
   if (scan(text, '"'//"'") > 0 .and. equal > scan(text, '"'//"'")) equal = 0_I4P
   if (equal > 0_I4P .and. (colon == 0_I4P .or. equal < colon)) then
      sample_names(k) = trim(adjustl(text(1:equal - 1_I4P)))
      if (len_trim(sample_names(k)) == 0 .or. &
          verify(trim(sample_names(k)), UNAME_CHARS) /= 0 .or. &
          verify(sample_names(k)(1:1), '0123456789') == 0) then
         call fail('plot: bad sampling variable name in "['//text//']"', iostat, iomsg)
         return
      endif
      body = text(equal + 1_I4P:)
      colon = top_colon(body)
   endif
   if (colon == 0_I4P) then
      call fail('plot: a sampling range [min:max] is expected, found "['//text//']"', iostat, iomsg)
      return
   endif
   rest = body(colon + 1_I4P:)
   call inline_end(body(1:colon - 1_I4P), sample_set(1, k), sample_range(1, k), iomsg, iostat, self)
   if (iostat /= 0_I4P) return
   colon = top_colon(rest)
   if (colon > 0_I4P) then
      call inline_end(rest(1:colon - 1_I4P), sample_set(2, k), sample_range(2, k), iomsg, iostat, self)
      if (iostat /= 0_I4P) return
      call range_value(self, trim(adjustl(rest(colon + 1_I4P:))), v, iostat, iomsg)
      if (iostat /= 0_I4P) then
         iomsg = 'plot: sampling interval: '//iomsg
         return
      endif
      if (v == 0.0_R8P) then
         call fail('plot: the sampling interval of "['//text//']" must not be 0', iostat, iomsg)
         return
      endif
      sample_step(k) = v
   else
      call inline_end(rest, sample_set(2, k), sample_range(2, k), iomsg, iostat, self)
   endif
   endsubroutine sampling_range


   subroutine pseudo_rows(rows, generated, pseudo, sample_range, sample_set, sample_step, self)
   !< The rows of the item's pseudo-file, as gnuplot 6.0's: `'+'` samples t over the sampling range, else trange
   !< (parametric and polar modes, or a set trange), else the x range (the data so far when autoscaled, [-10:10]
   !< without), `set samples` of them or by the interval; `'++'` a grid over urange (`set samples`) and vrange
   !< (`set isosamples`, the second value) or the ranges given, v from its maximum, scan lines apart.
   character(len=:), allocatable, intent(inout) :: generated
   integer(I4P), intent(inout) :: pseudo
   real(R8P), intent(inout) :: sample_range(2, 2)
   logical, intent(inout) :: sample_set(2, 2)
   real(R8P), intent(inout) :: sample_step(2)
   class(script_state),           intent(inout) :: self
   character(len=:), allocatable, intent(out) :: rows  !< Rows.
   type(byte_buffer)                          :: buf   !< Accumulated rows.
   real(R8P)                                  :: lo    !< First sample.
   real(R8P)                                  :: hi    !< Last sample.
   real(R8P)                                  :: step  !< Interval.
   real(R8P)                                  :: t     !< Sample.
   real(R8P)                                  :: ends(2, 2) !< u and v ranges.
   real(R8P)                                  :: steps(2)   !< u and v intervals.
   integer(I4P)                               :: counts(2)  !< u and v samples.
   integer(I4P)                               :: j     !< Sample counter.
   integer(I4P)                               :: jv    !< Scan line counter.
   integer(I4P)                               :: c     !< Column.
   logical                                    :: logx  !< Samples even on a log x axis.
   integer(I4P), parameter                    :: MAX_ROWS = 1000000_I4P !< Bound of an explicit sampling.

   rows = ''
   if (pseudo >= 3_I4P) then
      ! a splot function's iso-curves or a matrix's rows, generated before
      rows = generated
      return
   endif
   if (pseudo == 1_I4P) then
      logx = .false.
      associate(panel => self%figure%panels(self%figure%current))
         if (self%parametric .or. panel%polar) then
            lo = merge(-5.0_R8P, 0.0_R8P, self%parametric .and. .not. panel%polar)
            hi = merge(5.0_R8P, merge(360.0_R8P, 2.0_R8P * acos(-1.0_R8P), panel%degrees), &
                       self%parametric .and. .not. panel%polar)
            if (panel%taxis%min_fixed) lo = panel%taxis%min_user
            if (panel%taxis%max_fixed) hi = panel%taxis%max_user
         elseif (panel%taxis%min_fixed .and. panel%taxis%max_fixed) then
            lo = panel%taxis%min_user
            hi = panel%taxis%max_user
         else
            block
               real(R8P) :: x0(2)     !< Smallest abscissa, per x axis.
               real(R8P) :: x1(2)     !< Largest abscissa, per x axis.
               real(R8P) :: y0(2)     !< Smallest ordinate, per y axis.
               real(R8P) :: y1(2)     !< Largest ordinate, per y axis.
               logical   :: found(2)  !< Any point, per y axis.
               logical   :: xfound(2) !< Any point, per x axis.

               call panel%axes_extent(x0, x1, y0, y1, found, xfound)
               lo = -10.0_R8P
               hi = 10.0_R8P
               if (xfound(1)) then
                  lo = x0(1)
                  hi = x1(1)
               endif
            endblock
            if (panel%xaxis%min_fixed) lo = panel%xaxis%min_user
            if (panel%xaxis%max_fixed) hi = panel%xaxis%max_user
            if (panel%xaxis%plot_min_fixed) lo = panel%xaxis%plot_min
            if (panel%xaxis%plot_max_fixed) hi = panel%xaxis%plot_max
            logx = panel%xaxis%log .and. lo > 0.0_R8P .and. hi > 0.0_R8P
         endif
      endassociate
      if (sample_set(1, 1)) lo = sample_range(1, 1)
      if (sample_set(2, 1)) hi = sample_range(2, 1)
      if (any(sample_set(:, 1)) .or. sample_step(1) /= 0.0_R8P) then
         ! an explicit sampling range: from its start by the interval while inside it
         logx = .false.
         step = sample_step(1)
         if (step == 0.0_R8P) step = (hi - lo) / real(self%samples - 1_I4P, R8P)
         if (step == 0.0_R8P) step = 1.0_R8P
         do j = 0_I4P, MAX_ROWS
            t = lo + real(j, R8P) * step
            if (t < min(lo, hi) .or. t > max(lo, hi)) exit
            call buf%put_line(gnuplot_real(t))
         enddo
      else
         if (logx) then
            lo = log10(lo)
            hi = log10(hi)
         endif
         step = (hi - lo) / real(self%samples - 1_I4P, R8P)
         if (step == 0.0_R8P) step = 1.0_R8P
         do j = 0_I4P, self%samples - 1_I4P
            t = lo + real(j, R8P) * step
            if (logx) t = 10.0_R8P**t
            call buf%put_line(gnuplot_real(t))
         enddo
      endif
   else
      ends = self%uv_range
      do c = 1_I4P, 2_I4P
         if (sample_set(1, c)) ends(1, c) = sample_range(1, c)
         if (sample_set(2, c)) ends(2, c) = sample_range(2, c)
         if (sample_step(c) /= 0.0_R8P) then
            steps(c) = sample_step(c)
            counts(c) = max(1_I4P, int(floor((ends(2, c) - ends(1, c)) / steps(c)), I4P) + 1_I4P)
         else
            counts(c) = merge(self%samples, self%isosamples, c == 1_I4P)
            steps(c) = (ends(2, c) - ends(1, c)) / real(counts(c) - 1_I4P, R8P)
         endif
      enddo
      do jv = 0_I4P, counts(2) - 1_I4P
         if (jv > 0_I4P) call buf%put_line('')
         t = ends(2, 2) - real(jv, R8P) * steps(2)
         if (jv == counts(2) - 1_I4P) t = ends(1, 2)
         do j = 0_I4P, counts(1) - 1_I4P
            if (j == counts(1) - 1_I4P) then
               call buf%put_line(gnuplot_real(ends(2, 1))//' '//gnuplot_real(t))
            else
               call buf%put_line(gnuplot_real(ends(1, 1) + real(j, R8P) * steps(1))//' '//gnuplot_real(t))
            endif
         enddo
      enddo
   endif
   rows = buf%to_string()
   endsubroutine pseudo_rows


   subroutine inline_range(text, axis, dummy, iomsg, iostat, range_names, self, uv_given, uv_inline)
   !< An inline range `[min:max]` of the plot command (`text` without brackets): of x (`axis` 1), y (2), t (3,
   !< the first range in parametric mode), z (4, splot's third), u (5) or v (6, parametric splot's first two, for this
   !< plot); `[name=min:max]` of x or t also names the dummy variable; an empty or `*` end keeps the set one, as
   !< gnuplot.
   character(len=:), allocatable, intent(inout) :: dummy
   character(len=:), allocatable, intent(inout) :: iomsg
   integer(I4P),                  intent(inout) :: iostat
   character(len=64), intent(inout) :: range_names(2)
   class(script_state),           intent(inout) :: self
   logical, intent(inout) :: uv_given(2, 2)
   real(R8P), intent(inout) :: uv_inline(2, 2)
   character(len=*), intent(in)  :: text  !< Range text.
   integer(I4P),     intent(in)  :: axis  !< 1 x, 2 y, 3 t, 4 z.
   logical                       :: first !< A range of the dummy variable (x or t).
   character(len=:), allocatable :: body  !< Range without the dummy variable.
   integer(I4P)                  :: colon !< Separator.
   integer(I4P)                  :: equal !< Dummy variable separator.

   first = axis == 1_I4P .or. axis == 3_I4P .or. axis == 5_I4P
   body = text
   equal = index(text, '=', kind=I4P)
   colon = top_colon(text)
   ! a quoted time holds no dummy variable
   if (scan(text, '"'//"'") > 0 .and. equal > scan(text, '"'//"'")) equal = 0_I4P
   ! splot's y range names the second dummy variable too (`splot [x=-3:3] [y=-3:3] ...`, gnuplot)
   if ((first .or. (axis == 2_I4P .and. self%figure%panels(self%figure%current)%three_d) .or. axis == 6_I4P) .and. &
       equal > 0_I4P .and. (colon == 0_I4P .or. equal < colon)) then
      if (axis == 2_I4P .or. axis == 6_I4P) then
         range_names(2) = trim(adjustl(text(1:equal - 1_I4P)))
         if (len_trim(range_names(2)) == 0 .or. verify(trim(range_names(2)), UNAME_CHARS) /= 0 .or. &
             verify(range_names(2)(1:1), '0123456789') == 0) then
            call fail('plot: bad dummy variable name in "['//text//']"', iostat, iomsg)
            return
         endif
      else
         dummy = trim(adjustl(text(1:equal - 1_I4P)))
         if (len(dummy) == 0) then
            call fail('plot: bad dummy variable name in "['//text//']"', iostat, iomsg)
            return
         endif
         if (verify(dummy, UNAME_CHARS) /= 0 .or. &
             verify(dummy(1:1), '0123456789') == 0) then
            call fail('plot: bad dummy variable name in "['//text//']"', iostat, iomsg)
            return
         endif
         range_names(1) = dummy
      endif
      body = text(equal + 1_I4P:)
      colon = top_colon(body)
   endif
   if (len_trim(body) == 0) return
   if (colon == 0_I4P) then
      call fail('plot: inline range "['//text//']": [min:max] expected', iostat, iomsg)
      return
   endif
   if (axis >= 5_I4P) then
      call inline_end(body(1:colon - 1_I4P), uv_given(1, axis - 4_I4P), uv_inline(1, axis - 4_I4P), iomsg, iostat, self)
      if (iostat == 0_I4P) call inline_end(body(colon + 1_I4P:), uv_given(2, axis - 4_I4P), uv_inline(2, axis - 4_I4P), iomsg, &
            iostat, self)
      return
   endif
   associate(panel => self%figure%panels(self%figure%current))
      if (axis == 4_I4P) then
         call inline_end(body(1:colon - 1_I4P), panel%zaxis%plot_min_fixed, panel%zaxis%plot_min, iomsg, iostat, self)
         if (iostat == 0_I4P) call inline_end(body(colon + 1_I4P:), panel%zaxis%plot_max_fixed, panel%zaxis%plot_max, iomsg, &
               iostat, self)
      elseif (axis == 3_I4P) then
         call inline_end(body(1:colon - 1_I4P), panel%taxis%plot_min_fixed, panel%taxis%plot_min, iomsg, iostat, self)
         if (iostat == 0_I4P) call inline_end(body(colon + 1_I4P:), panel%taxis%plot_max_fixed, panel%taxis%plot_max, iomsg, &
               iostat, self)
      elseif (axis == 1_I4P) then
         call inline_end(body(1:colon - 1_I4P), panel%xaxis%plot_min_fixed, panel%xaxis%plot_min, iomsg, iostat, self)
         if (iostat == 0_I4P) call inline_end(body(colon + 1_I4P:), panel%xaxis%plot_max_fixed, panel%xaxis%plot_max, iomsg, &
               iostat, self)
      else
         call inline_end(body(1:colon - 1_I4P), panel%yaxis%plot_min_fixed, panel%yaxis%plot_min, iomsg, iostat, self)
         if (iostat == 0_I4P) call inline_end(body(colon + 1_I4P:), panel%yaxis%plot_max_fixed, panel%yaxis%plot_max, iomsg, &
               iostat, self)
      endif
   endassociate
   endsubroutine inline_range


   subroutine inline_end(text, fixed, value, iomsg, iostat, self)
   !< One end of an inline range: empty or `*` keeps the set one, else a number or a constant expression.
   character(len=:), allocatable, intent(inout) :: iomsg
   integer(I4P),                  intent(inout) :: iostat
   class(script_state),           intent(inout) :: self
   character(len=*), intent(in)    :: text  !< End text.
   logical,          intent(inout) :: fixed !< End given.
   real(R8P),        intent(inout) :: value !< End value.
   real(R8P)                       :: v     !< Parsed value.

   if (len_trim(text) == 0 .or. trim(adjustl(text)) == '*') return
   call range_value(self, trim(adjustl(text)), v, iostat, iomsg)
   if (iostat /= 0_I4P) then
      iomsg = 'plot: inline range: '//iomsg
      return
   endif
   fixed = .true.
   value = v
   endsubroutine inline_end


   function named_index(name, file, iomsg, iostat, self) result(k)
   !< The dataset (from 0) after the comment line of the item's file starting with `name` (the comment characters and
   !< blanks before it removed), as gnuplot; datasets apart at two blank lines; fails the plot if none.
   character(len=:), allocatable, intent(inout) :: file
   character(len=:), allocatable, intent(inout) :: iomsg
   integer(I4P),                  intent(inout) :: iostat
   class(script_state),           intent(inout) :: self
   character(len=*), intent(in)  :: name  !< Dataset name.
   integer(I4P)                  :: k     !< Dataset.
   character(len=:), allocatable :: text  !< File or datablock content.
   character(len=:), allocatable :: line  !< Current line.
   integer(I4P)                  :: p     !< Line start.
   integer(I4P)                  :: q     !< Line end.
   integer(I4P)                  :: blank !< Blank lines in a row.
   logical                       :: seen  !< Data rows read.
   logical                       :: named !< The name found.
   logical                       :: found !< Datablock found.

   k = 0_I4P
   if (is_datablock(file)) then
      call self%symbols%string_of(file, text, found)
   else
      found = read_whole(file, text)
   endif
   if (.not. found) then
      call fail('plot: index "'//name//'": cannot read "'//file//'"', iostat, iomsg)
      return
   endif
   blank = 0_I4P
   seen = .false.
   named = .false.
   p = 1_I4P
   do while (p <= len(text, kind=I4P))
      q = index(text(p:), new_line('a'), kind=I4P)
      if (q == 0_I4P) then
         q = len(text, kind=I4P) + 1_I4P
      else
         q = p + q - 1_I4P
      endif
      line = trim(adjustl(text(p:q - 1_I4P)))
      p = q + 1_I4P
      if (len(line) == 0) then
         blank = blank + 1_I4P
      elseif (scan(line(1:1), self%comments) > 0) then
         line = trim(adjustl(line(verify(line, self%comments//' '//achar(9)):)))
         if (index(line, name) == 1) named = .true.
      else
         if (seen .and. blank >= 2_I4P) k = k + 1_I4P
         blank = 0_I4P
         seen = .true.
         if (named) return
      endif
   enddo
   call fail('plot: index "'//name//'": no dataset of that name in "'//file//'"', iostat, iomsg)
   endfunction named_index


   subroutine split_xtic(spec, column, iostat, iomsg, keyed, field, axis, self)
   !< Remove a last `using` field `xtic(...)` or `xticlabels(...)` (any gnuplot abbreviation between, `xticlabel`)
   !< from `spec`, returning its `field`: a column N
   !< (`column` N), or a string expression (`xtic(strcol(1) . ' K')`, `xtic("a")` the same text on every row;
   !< `column` 1), `column` 0 if none; `key(N)` (the row names of a spider plot) likewise, with `keyed` true.
   !< `x2tic(...)`, `ytic(...)`, `y2tic(...)` (and their `ticlabels` forms) likewise, the labels on that `axis`.
   class(script_state),           intent(inout) :: self
   character(len=:), allocatable, intent(inout) :: spec   !< `using` specification.
   integer(I4P),                  intent(out)   :: column !< Label column, 0 for none.
   integer(I4P),                  intent(inout) :: iostat !< Status.
   character(len=:), allocatable, intent(inout) :: iomsg  !< Error message.
   logical,                       intent(out)   :: keyed  !< The field is `key(N)`.
   type(expression_object),       intent(inout) :: field  !< Label field.
   character(len=2),              intent(out)   :: axis   !< Axis of the labels.
   character(len=:), allocatable                :: last   !< Last field.
   character(len=:), allocatable                :: head   !< Its function name.
   character(len=:), allocatable                :: inner  !< Argument of the label field.
   integer(I4P)                                 :: k      !< Character counter.
   integer(I4P)                                 :: depth  !< Parenthesis depth.
   integer(I4P)                                 :: cut    !< Last top-level colon, 0 for none.
   real(R8P)                                    :: v      !< Column number.

   column = 0_I4P
   keyed = .false.
   axis = 'x'
   depth = 0_I4P
   cut = 0_I4P
   do k = 1_I4P, len(spec, kind=I4P)
      select case (spec(k:k))
      case ('(')
         depth = depth + 1_I4P
      case (')')
         depth = depth - 1_I4P
      case (':')
         if (depth == 0_I4P) cut = k
      endselect
   enddo
   last = spec(cut + 1_I4P:)
   keyed = index(last, 'key(') == 1
   head = ''
   if (index(last, '(') > 1) head = last(1:index(last, '(') - 1)
   ! gnuplot's xtic$labels: xtic, xticl, ..., xticlabel, xticlabels
   if (gnuplot_abbreviates(head, 'xtic$labels')) then
      axis = 'x'
   elseif (gnuplot_abbreviates(head, 'x2tic$labels')) then
      axis = 'x2'
   elseif (gnuplot_abbreviates(head, 'ytic$labels')) then
      axis = 'y'
   elseif (gnuplot_abbreviates(head, 'y2tic$labels')) then
      axis = 'y2'
   elseif (.not. keyed) then
      return
   endif
   inner = last(index(last, '(') + 1:len(last) - 1)
   if (last(len(last):len(last)) /= ')') then
      call fail('plot: xtic needs a column number or an expression, xtic(1), found "'//last//'"', iostat, iomsg)
      return
   endif
   if (to_number(inner, v)) then
      if (v < 1.0_R8P .or. v /= aint(v)) then
         call fail('plot: xtic needs a column number, xtic(1), found "'//last//'"', iostat, iomsg)
         return
      endif
      column = int(v, I4P)
      call field%set_column(column)
   elseif (keyed) then
      call fail('plot: key needs a column number, key(1), found "'//last//'"', iostat, iomsg)
      return
   else
      call field%compile(inner, iostat, iomsg, degrees=self%figure%panels(self%figure%current)%degrees, &
                         symbols=self%symbols)
      if (iostat /= 0_I4P) then
         iomsg = 'plot: xtic: '//iomsg
         return
      endif
      column = 1_I4P
   endif
   if (cut == 0_I4P) then
      call fail('plot: xtic(N) labels a value: using Y:xtic(N) or X:Y:xtic(N)', iostat, iomsg)
      return
   endif
   spec = spec(1:cut - 1_I4P)
   endsubroutine split_xtic


   subroutine fill_words(words, i, iomsg, iostat, tokens)
   !< Fill style words of an item after `fs`, up to the next item option or comma: `empty`, `transparent`, `solid`
   !< and its density, `border` and its color (`lc [rgb] C`, `-1`), `noborder`, `pattern` (refused later).
   integer(I4P), intent(inout) :: i
   character(len=:), allocatable, intent(inout) :: iomsg
   integer(I4P),                  intent(inout) :: iostat
   type(token_object),            intent(in)    :: tokens(:)
   character(len=:), allocatable, intent(out) :: words !< Fill style words.
   character(len=:), allocatable              :: w     !< Current word.
   character(len=:), allocatable              :: prev  !< Previous word.
   real(R8P)                                  :: v     !< Number.

   words = ''
   prev = ''
   do while (i < size(tokens, kind=I4P))
      if (tokens(i + 1_I4P)%kind == TOKEN_COMMA) exit
      w = tokens(i + 1_I4P)%text
      ! gnuplot's abbreviations (parse_fillstyle): bo$rder, nobo$rder, tr$ansparent, s$olid, e$mpty, p$attern
      if (tokens(i + 1_I4P)%kind == TOKEN_WORD .and. prev /= 'lc' .and. prev /= 'linecolor' .and. &
          prev /= 'rgb' .and. prev /= 'rgbcolor') then
         if (keyword(w, 'border', 2_I4P)) then
            w = 'border'
         elseif (keyword(w, 'noborder', 4_I4P)) then
            w = 'noborder'
         elseif (keyword(w, 'transparent', 2_I4P)) then
            w = 'transparent'
         elseif (keyword(w, 'solid', 2_I4P)) then
            w = 'solid'
         elseif (keyword(w, 'empty', 2_I4P)) then
            w = 'empty'
         elseif (keyword(w, 'pattern', 2_I4P)) then
            w = 'pattern'
         endif
      endif
      if (tokens(i + 1_I4P)%kind == TOKEN_STRING .or. prev == 'rgb' .or. prev == 'rgbcolor' .or. &
          ((prev == 'lc' .or. prev == 'linecolor') .and. w /= 'rgb' .and. w /= 'rgbcolor')) then
         ! a color: only after lc or rgb
         if (.not. (prev == 'lc' .or. prev == 'linecolor' .or. prev == 'rgb' .or. prev == 'rgbcolor')) exit
      elseif (is_word(w, 'empty transparent solid border noborder pattern segments')) then
      elseif ((w == 'lc' .or. w == 'linecolor') .and. prev == 'border') then
      elseif ((w == 'rgb' .or. w == 'rgbcolor') .and. (prev == 'lc' .or. prev == 'linecolor')) then
      elseif (to_number(w, v) .and. (prev == 'solid' .or. prev == 'border' .or. prev == 'pattern' .or. &
                                      prev == 'segments')) then
      else
         exit
      endif
      words = words//' '//w
      prev = w
      i = i + 1_I4P
   enddo
   if (len(words) == 0) call fail('plot: fs needs a fill style (empty, solid D, border, noborder)', iostat, iomsg)
   endsubroutine fill_words


   function substring_range(text, head_piece, iomsg, iostat, self) result(ok)
   !< The substring range `i:j` (`[i:j]`, `[i:]`, `[:j]`) of a column header title into `head_piece`.
   integer(I4P), intent(inout) :: head_piece(2)
   character(len=:), allocatable, intent(inout) :: iomsg
   integer(I4P),                  intent(inout) :: iostat
   class(script_state),           intent(inout) :: self
   character(len=*), intent(in) :: text !< Range, brackets removed.
   logical                      :: ok   !< Success.
   integer(I4P)                 :: c    !< Colon.
   real(R8P)                    :: v    !< End.

   ok = .false.
   c = index(text, ':', kind=I4P)
   if (c == 0_I4P) then
      call fail('plot: title: columnhead(N)[i:j] expected, found "['//text//']"', iostat, iomsg)
      return
   endif
   head_piece = [1_I4P, huge(1_I4P)]
   if (len_trim(text(1:c - 1_I4P)) > 0 .and. trim(adjustl(text(1:c - 1_I4P))) /= '*') then
      call range_value(self, text(1:c - 1_I4P), v, iostat, iomsg)
      if (iostat /= 0_I4P) return
      head_piece(1) = max(1_I4P, int(v, I4P))
   endif
   if (len_trim(text(c + 1_I4P:)) > 0 .and. trim(adjustl(text(c + 1_I4P:))) /= '*') then
      call range_value(self, text(c + 1_I4P:), v, iostat, iomsg)
      if (iostat /= 0_I4P) return
      head_piece(2) = int(v, I4P)
   endif
   ok = .true.
   endfunction substring_range


   function header_title(set, data, fields, title_column) result(name)
   !< Header of the column titling the item in dataset `set`: `title_column`, or the first column the y field reads;
   !< empty if none, as gnuplot.
   type(datafile_object), intent(inout) :: data
   type(expression_object), allocatable, intent(inout) :: fields(:)
   integer(I4P), intent(inout) :: title_column
   integer(I4P), intent(in)      :: set  !< Dataset.
   character(len=:), allocatable :: name !< Title.
   integer(I4P)                  :: c    !< Column.
   type(expression_object)       :: y    !< y field on the header.
   character(len=:), allocatable :: names(:) !< Header names.

   c = title_column
   if (c == 0_I4P) then
      call data%header_names(set, names)
      y = fields(2)%resolve(names)
      c = y%first_column()
   endif
   name = data%column_header(set, c)
   endfunction header_title


   subroutine sample_functions(functions, own_range, own_set, self, sharpens, slots, yfunctions)
   !< Sample the functions at `self%samples` abscissae over the x range of the data before its tick extension (the
   !< user ends, the data extent, else the axis default range): evenly, in log x on a log axis. A function on the
   !< second x axis over its range, that of the first x axis if it has neither data nor ends of its own (gnuplot).
   type(expression_object), allocatable, intent(inout) :: functions(:)
   real(R8P),        allocatable, intent(inout) :: own_range(:,:)
   logical,          allocatable, intent(inout) :: own_set(:,:)
   class(script_state),           intent(inout) :: self
   logical,                 allocatable, intent(inout) :: sharpens(:)
   integer(I4P),            allocatable, intent(inout) :: slots(:)
   type(expression_object), allocatable, intent(inout) :: yfunctions(:)
   real(R8P), allocatable :: xs(:)     !< Sample abscissae.
   real(R8P), allocatable :: xs2(:)    !< Sample abscissae on the second x axis.
   real(R8P), allocatable :: ys(:)     !< Sample values.
   real(R8P)              :: xmin(2)   !< Smallest data abscissa, per x axis.
   real(R8P)              :: xmax(2)   !< Largest data abscissa, per x axis.
   real(R8P)              :: ymin(2)   !< Smallest data ordinates, unused.
   real(R8P)              :: ymax(2)   !< Largest data ordinates, unused.
   real(R8P)              :: lo        !< Range start.
   real(R8P)              :: hi        !< Range end.
   logical                :: found(2)  !< Any data per y axis.
   logical                :: xfound(2) !< Any data per x axis.
   logical                :: ok(2)     !< Placeable samples, per x axis.
   integer(I4P)           :: n         !< Samples.
   integer(I4P)           :: f         !< Function counter.
   integer(I4P)           :: j         !< Sample counter.

   n = self%samples
   associate(panel => self%figure%panels(self%figure%current))
      if (self%parametric .and. .not. panel%polar) then
         ! gnuplot `set parametric`: x(t), y(t) over trange, [-5:5] by default
         lo = -5.0_R8P
         hi = 5.0_R8P
         if (panel%taxis%min_fixed) lo = panel%taxis%min_user
         if (panel%taxis%max_fixed) hi = panel%taxis%max_user
         if (panel%taxis%plot_min_fixed) lo = panel%taxis%plot_min
         if (panel%taxis%plot_max_fixed) hi = panel%taxis%plot_max
         allocate(xs(n), ys(n))
         do f = 1_I4P, size(functions, kind=I4P)
            do j = 1_I4P, n
               xs(j) = lo + real(j - 1_I4P, R8P) * ((hi - lo) / real(n - 1_I4P, R8P))
            enddo
            xs(n) = hi
            do j = 1_I4P, n
               ys(j) = yfunctions(f)%value_at(xs(j), host=self)
               xs(j) = functions(f)%value_at(xs(j), host=self)
            enddo
            call panel%resample(slots(f), xs, ys)
         enddo
         return
      endif
      if (panel%polar) then
         ! over trange, a full turn by default, as gnuplot
         lo = 0.0_R8P
         hi = merge(360.0_R8P, 2.0_R8P * acos(-1.0_R8P), panel%degrees)
         if (panel%taxis%min_fixed) lo = panel%taxis%min_user
         if (panel%taxis%max_fixed) hi = panel%taxis%max_user
         ! an inline [t=a:b] of this plot
         if (panel%taxis%plot_min_fixed) lo = panel%taxis%plot_min
         if (panel%taxis%plot_max_fixed) hi = panel%taxis%plot_max
         allocate(xs(n), ys(n))
         do j = 1_I4P, n
            xs(j) = lo + real(j - 1_I4P, R8P) * ((hi - lo) / real(n - 1_I4P, R8P))
         enddo
         xs(n) = hi
         do f = 1_I4P, size(functions, kind=I4P)
            do j = 1_I4P, n
               ys(j) = functions(f)%value_at(xs(j), host=self)
            enddo
            call panel%resample(slots(f), xs, ys)
         enddo
         return
      endif
      ! the functions are still empty: the extent is the data one
      call panel%axes_extent(xmin, xmax, ymin, ymax, found, xfound)
      call panel%xaxis%range_of(xmin(1), xmax(1), xfound(1), lo, hi)
      call sample_grid(panel%xaxis%log, lo, hi, xs, ok(1), self)
      if (xfound(2) .or. panel%x2axis%min_fixed .or. panel%x2axis%max_fixed .or. panel%x2axis%plot_min_fixed .or. &
          panel%x2axis%plot_max_fixed) call panel%x2axis%range_of(xmin(2), xmax(2), xfound(2), lo, hi)
      call sample_grid(panel%x2axis%log, lo, hi, xs2, ok(2), self)
      allocate(ys(n))
      do f = 1_I4P, size(functions, kind=I4P)
         associate(series => panel%series(slots(f)))
            if (any(own_set(:, f))) then
               ! its own sampling range, the axis ends for those not given
               block
                  real(R8P), allocatable :: grid(:) !< Abscissae of the item.
                  real(R8P)              :: ends(2) !< Item range.
                  logical                :: good    !< Placeable samples.

                  if (.not. ok(merge(2_I4P, 1_I4P, series%x2))) cycle
                  if (series%x2) then
                     ends = [xs2(1), xs2(size(xs2))]
                  else
                     ends = [xs(1), xs(size(xs))]
                  endif
                  where (own_set(:, f)) ends = own_range(:, f)
                  call sample_grid(merge(panel%x2axis%log, panel%xaxis%log, series%x2), ends(1), ends(2), grid, &
                                   good, self)
                  if (.not. good) cycle
                  do j = 1_I4P, n
                     ys(j) = functions(f)%value_at(grid(j), host=self)
                  enddo
                  call panel%resample(slots(f), grid, ys)
               endblock
               cycle
            endif
            ! a log axis on a non-positive range is reported by the rendering
            if (.not. ok(merge(2_I4P, 1_I4P, series%x2))) cycle
            do j = 1_I4P, n
               if (series%x2) then
                  ys(j) = functions(f)%value_at(xs2(j), host=self)
               else
                  ys(j) = functions(f)%value_at(xs(j), host=self)
               endif
            enddo
            if (sharpens(f)) then
               block
                  real(R8P), allocatable :: sx(:) !< Sharpened abscissae.
                  real(R8P), allocatable :: sy(:) !< Sharpened values.

                  if (series%x2) then
                     call sharpened(functions(f), xs2, ys, sx, sy, host=self)
                  else
                     call sharpened(functions(f), xs, ys, sx, sy, host=self)
                  endif
                  call panel%resample(slots(f), sx, sy)
               endblock
            elseif (series%x2) then
               call panel%resample(slots(f), xs2, ys)
            else
               call panel%resample(slots(f), xs, ys)
            endif
         endassociate
      enddo
   endassociate
   endsubroutine sample_functions


   subroutine sample_grid(log, lo, hi, xs, ok, self)
   !< `self%samples` abscissae from `lo` to `hi`, evenly, in log x on a `log` axis; `ok` false (no samples) for a log
   !< axis on a non-positive range.
   class(script_state),           intent(inout) :: self
   logical,                intent(in)  :: log   !< Log axis.
   real(R8P),              intent(in)  :: lo    !< Range start.
   real(R8P),              intent(in)  :: hi    !< Range end.
   real(R8P), allocatable, intent(out) :: xs(:) !< Sample abscissae.
   logical,                intent(out) :: ok    !< Samples placeable.
   real(R8P)                           :: a     !< Range start, log10 on a log axis.
   real(R8P)                           :: step  !< Sample spacing, in log10 on a log axis.
   integer(I4P)                        :: m     !< Samples.
   integer(I4P)                        :: j     !< Sample counter.

   m = self%samples
   ok = .not. (log .and. (lo <= 0.0_R8P .or. hi <= 0.0_R8P))
   if (.not. ok) return
   a = lo
   if (log) a = log10(lo)
   ! never hi - lo, which overflows on extreme ends
   if (log) then
      step = log10(hi) / real(m - 1_I4P, R8P) - a / real(m - 1_I4P, R8P)
   else
      step = hi / real(m - 1_I4P, R8P) - lo / real(m - 1_I4P, R8P)
   endif
   allocate(xs(m))
   do j = 1_I4P, m
      xs(j) = a + real(j - 1_I4P, R8P) * step
      if (log) xs(j) = 10.0_R8P**xs(j)
   enddo
   ! exact ends: a sample past an autoscaled end would widen the axis by a rounding error
   xs(1) = lo
   xs(m) = hi
   endsubroutine sample_grid

   recursive subroutine watch_output(self, iostat, iomsg)
   !< The output of a plot with watchpoints: the hits found (watch_hits), the figure saved with their labels, which
   !< belong to this plot only (unset after).
   class(script_state),          intent(inout) :: self    !< Interpreter.
   integer(I4P),                  intent(out)   :: iostat  !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg   !< Error message.
   character(len=:), allocatable                :: message !< Error message of an unset.
   integer(I4P)                                 :: nlabels !< Hit labels added.
   integer(I4P)                                 :: status  !< Status of an unset.
   integer(I4P)                                 :: k       !< Label.

   call watch_hits(self, nlabels, iostat, iomsg)
   if (iostat /= 0_I4P) return
   call save_output(self, iostat, iomsg)
   do k = 1_I4P, nlabels
      call self%run_text('unset label '//trim(int_str(int(WATCH_TAG + k, I8P))), status, message)
   enddo
   endsubroutine watch_output

   recursive subroutine watch_hits(self, nlabels, iostat, iomsg)
   !< The hits of the last plot's watchpoints, as gnuplot 6.0's watch_line: the figure laid out for its ranges, each
   !< segment of a watched curve drawn with lines or linespoints (consecutive defined points) that spans the target
   !< hits it where linear interpolation reaches it (functions too: gnuplot refines a function's hit by evaluating it,
   !< foresight interpolates), kept when inside the x range and the curve's y range, a hit on the end of the previous
   !< segment (within 3e-8) dropped; WATCH_N holds hit k as the complex x + iy; with `set style watchpoint labels`,
   !< each hit gets a label "x : y" (the axes' tick formats, %.3h for gnuplot's default) with a point, tagged
   !< WATCH_TAG + k (`nlabels` of them, unset by the caller after the output).
   class(script_state),          intent(inout), target :: self !< Interpreter (the host of the figure's link maps).
   integer(I4P),                  intent(out)   :: nlabels !< Labels added.
   integer(I4P),                  intent(out)   :: iostat  !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg   !< Error message.
   real(R8P), parameter                         :: EPS = 3.0e-8_R8P !< gnuplot's duplicate distance.
   integer(I4P)                                 :: k, j    !< Counters.
   real(R8P)                                    :: x1, y1, z1, x2, y2, z2, hx, hy, ylo, yhi
   real(R8P)                                    :: f1, f2  !< The watched coordinate at the segment's ends.
   type(value_list)                             :: hits    !< WATCH_N.
   logical                                      :: lines   !< The curve is drawn with lines (else not watched, no
                                                           !< WATCH_N, as gnuplot's init_watch of plot_lines).

   iostat = 0_I4P
   iomsg = ''
   nlabels = 0_I4P
   ! the link maps (`set link ... via`, `set nonlinear`) may call this interpreter's function blocks
   self%figure%host => self
   call self%figure%measure
   self%figure%host => null()
   do k = 1_I4P, size(self%watches, kind=I4P)
      associate(w => self%watches(k))
         if (allocated(w%hits)) deallocate(w%hits)
         allocate(w%hits(2, 0))
         lines = .false.
         if (w%panel >= 1_I4P .and. w%panel <= size(self%figure%panels, kind=I4P)) then
            associate(panel => self%figure%panels(w%panel))
               if (allocated(panel%series) .and. .not. panel%polar) then
                  if (w%series >= 1_I4P .and. w%series <= size(panel%series, kind=I4P)) then
                     associate(c => panel%series(w%series))
                        ylo = panel%yaxis%lo
                        yhi = panel%yaxis%hi
                        if (c%y2) then
                           ylo = panel%y2axis%lo
                           yhi = panel%y2axis%hi
                        endif
                        lines = c%style%with == WITH_LINES .or. c%style%with == WITH_LINESPOINTS
                        if (lines .and. allocated(c%x) .and. allocated(c%y)) then
                           do j = 2_I4P, size(c%x, kind=I4P)
                              x1 = c%x(j - 1_I4P)
                              y1 = c%y(j - 1_I4P)
                              x2 = c%x(j)
                              y2 = c%y(j)
                              if (.not. (ieee_is_finite(x1) .and. ieee_is_finite(y1) .and. ieee_is_finite(x2) .and. &
                                         ieee_is_finite(y2))) cycle
                              select case (w%axis)
                              case (1_I4P)
                                 f1 = x1
                                 f2 = x2
                              case (2_I4P)
                                 f1 = y1
                                 f2 = y2
                              case default
                                 if (.not. allocated(c%zvalues)) exit
                                 if (size(c%zvalues) /= size(c%x)) exit
                                 z1 = c%zvalues(j - 1_I4P)
                                 z2 = c%zvalues(j)
                                 if (.not. (ieee_is_finite(z1) .and. ieee_is_finite(z2))) cycle
                                 f1 = z1
                                 f2 = z2
                              endselect
                              if (.not. inrange(w%target, f1, f2)) cycle
                              if (f2 == f1) cycle
                              select case (w%axis)
                              case (1_I4P)
                                 hx = w%target
                                 hy = y1 + (y2 - y1) * (w%target - x1) / (x2 - x1)
                              case (2_I4P)
                                 hy = w%target
                                 hx = x1 + (x2 - x1) * (w%target - y1) / (y2 - y1)
                              case default
                                 hx = x1 + (x2 - x1) * (w%target - f1) / (f2 - f1)
                                 hy = y1 + (y2 - y1) * (w%target - f1) / (f2 - f1)
                              endselect
                              if (.not. inrange(hx, panel%xaxis%lo, panel%xaxis%hi)) cycle
                              if (.not. inrange(hy, ylo, yhi)) cycle
                              if (size(w%hits, 2) > 0) then
                                 if (abs(hx - w%hits(1, size(w%hits, 2))) < EPS .and. &
                                     abs(hy - w%hits(2, size(w%hits, 2))) < EPS) cycle
                              endif
                              w%hits = reshape([w%hits, [hx, hy]], [2, size(w%hits, 2) + 1])
                           enddo
                        endif
                     endassociate
                  endif
               endif
            endassociate
         endif
         ! WATCH_N: hit k the complex x + iy
         if (.not. lines) cycle
         if (allocated(hits%items)) deallocate(hits%items)
         if (allocated(hits%set)) deallocate(hits%set)
         allocate(hits%items(size(w%hits, 2)), hits%set(size(w%hits, 2)))
         hits%set = .true.
         do j = 1_I4P, size(w%hits, 2, kind=I4P)
            hits%items(j) = value_object()
            hits%items(j)%r = w%hits(1, j)
            hits%items(j)%im = w%hits(2, j)
         enddo
         call self%symbols%store_array('WATCH_'//trim(int_str(int(w%number, I8P))), hits, iostat, iomsg)
         if (iostat /= 0_I4P) return
      endassociate
   enddo
   if (.not. self%watch_labels) return
   ! the labels of the hits, gnuplot's default style: left of a point, offset half a character, black
   do k = 1_I4P, size(self%watches, kind=I4P)
      associate(w => self%watches(k))
         do j = 1_I4P, size(w%hits, 2, kind=I4P)
            nlabels = nlabels + 1_I4P
            call self%run_text('set label '//trim(int_str(int(WATCH_TAG + nlabels, I8P)))//' '// &
                               hit_text(self, w, j)//' at '//real_text(w%hits(1, j))//', '// &
                               real_text(w%hits(2, j))//' left offset character 0.5, 0.5 point pt 1 lc black'// &
                               self%watch_label_options, iostat, iomsg)
            if (iostat /= 0_I4P) then
               iomsg = 'plot: watchpoint label: '//iomsg
               return
            endif
         enddo
      endassociate
   enddo
   contains
      pure function inrange(z, a, b) result(yes)
      !< gnuplot's inrange: `z` within [a, b] or [b, a].
      real(R8P), intent(in) :: z, a, b !< Value and ends.
      logical               :: yes     !< Inside.

      if (a < b) then
         yes = z >= a .and. z <= b
      else
         yes = z >= b .and. z <= a
      endif
      endfunction inrange
   endsubroutine watch_hits

   subroutine write_table(self, iostat, iomsg)
   !< `set table`: the points of the current panel's series as gnuplot 6.0 tabulates them, a block per series (`#
   !< Curve K of N, M points`, its title, the column names) whose rows are the values in the axis formats (`set
   !< format`, `% h` by default) and a flag, `i` in range, `o` outside a fixed range, `u` undefined; the columns: `x y
   !< type`, with `ylow yhigh` (y error bars), `xlow xhigh` (x error bars, boxes), both (xy error bars), `y1 y2`
   !< (filled curves between two curves) or `x y label` (labels). With `set table ... markdown` (foresight) each series of
   !< a 2D plot is a Markdown pipe table instead: its title a paragraph before it, the same columns without `type`
   !< (undefined points as `NaN`, the breaks of a curve left out), the numbers in the axis formats, right aligned.
   class(script_state),          intent(inout) :: self   !< Interpreter.
   integer(I4P),                  intent(out)   :: iostat !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg  !< Error message.
   character(len=:), allocatable                :: text   !< Table.
   character(len=:), allocatable                :: xfmt   !< x format.
   character(len=:), allocatable                :: yfmt   !< y format.
   character(len=:), allocatable                :: names  !< Column names.
   character(len=:), allocatable                :: row    !< One row.
   character(len=:), allocatable                :: old    !< Datablock lines before.
   character(len=1)                             :: flag   !< Point flag.
   logical                                      :: found  !< Datablock found.
   integer(I4P)                                 :: n      !< Series.
   integer(I4P)                                 :: k      !< Series counter.
   integer(I4P)                                 :: p      !< Point counter.
   integer(I4P)                                 :: unit   !< File unit.
   character(len=:), allocatable                :: zfmt   !< z format.
   integer(I4P)                                 :: nsurf  !< Surfaces of a splot.
   integer(I4P)                                 :: isurf  !< Surface counter.
   integer(I4P)                                 :: d      !< Dataset counter.
   integer(I4P)                                 :: j      !< Scan counter.
   integer(I4P)                                 :: q      !< Scan.
   integer(I4P)                                 :: curve  !< Iso-curve number within its surface.
   type(markdown_builder)                       :: md     !< The Markdown tables (`set table ... markdown`).
   character(len=1)                             :: sp     !< Field separator of a row: a blank, a Markdown table's
                                                          !< unit separator (its fields may hold blanks).

   iostat = 0_I4P
   iomsg = ''
   text = ''
   associate(panel => self%figure%panels(self%figure%current))
      n = 0_I4P
      if (allocated(panel%series)) n = size(panel%series, kind=I4P)
      sp = ' '
      if (self%table_markdown) sp = achar(31)
      if (panel%three_d .and. self%table_markdown) then
         call fail('set table markdown: 2D plots and with table only, not splot', iostat, iomsg)
         return
      endif
      if (panel%three_d) then
         ! splot, as gnuplot 6.0 tabulates it: a surface per dataset of each item (`# Surface K of N surfaces`, the item
         ! title on its first), its grid scans (the data ones last first, gnuplot's order) as `# IsoCurve J, M points`,
         ! rows `x y z type`
         xfmt = axis_format(panel%xaxis%tics%format, panel%xaxis%time)
         yfmt = axis_format(panel%yaxis%tics%format, panel%yaxis%time)
         zfmt = axis_format(panel%zaxis%tics%format, panel%zaxis%time)
         nsurf = 0_I4P
         do k = 1_I4P, n
            if (.not. allocated(panel%series(k)%scans)) cycle
            if (panel%series(k)%grid_scans > 0_I4P) &
               nsurf = nsurf + maxval(panel%series(k)%scan_sets(1:panel%series(k)%grid_scans)) - &
                       minval(panel%series(k)%scan_sets(1:panel%series(k)%grid_scans)) + 1_I4P
         enddo
         isurf = 0_I4P
         do k = 1_I4P, n
            associate(series => panel%series(k))
               if (.not. allocated(series%scans)) cycle
               if (series%grid_scans == 0_I4P) cycle
               do d = minval(series%scan_sets(1:series%grid_scans)), maxval(series%scan_sets(1:series%grid_scans))
                  ! gnuplot's print_3dtable: a blank line before each block
                  text = text//new_line('a')//'# Surface '//int_str(int(isurf, I8P))//' of '// &
                         int_str(int(nsurf, I8P))//' surfaces'//new_line('a')
                  if (d == minval(series%scan_sets(1:series%grid_scans)) .and. len(series%title) > 0) &
                     text = text//new_line('a')//'# Curve title: "'//series%title//'"'//new_line('a')
                  if (panel%view3d%surface .and. .not. series%no_surface) then
                     curve = 0_I4P
                     do j = 1_I4P, series%grid_scans
                        q = merge(series%grid_scans + 1_I4P - j, j, series%data_scans)
                        if (series%scan_sets(q) /= d) cycle
                        text = text//new_line('a')//'# IsoCurve '//int_str(int(curve, I8P))//', '// &
                               int_str(int(series%scans(2, q) - series%scans(1, q) + 1_I4P, I8P))//' points'// &
                               new_line('a')//'# x y z type'//new_line('a')
                        do p = series%scans(1, q), series%scans(2, q)
                           flag = 'i'
                           if (.not. (ieee_is_finite(series%x(p)) .and. ieee_is_finite(series%y(p)) .and. &
                                      ieee_is_finite(series%z(p)))) then
                              flag = 'u'
                           elseif (outside(series%x(p), panel%xaxis) .or. outside(series%y(p), panel%yaxis) .or. &
                                   outside(series%z(p), panel%zaxis)) then
                              flag = 'o'
                           endif
                           text = text//number(series%x(p), xfmt)//' '//number(series%y(p), yfmt)//' '// &
                                  number(series%z(p), zfmt)//' '//flag//new_line('a')
                        enddo
                        curve = curve + 1_I4P
                     enddo
                     text = text//new_line('a')
                  endif
                  ! the contour lines (set contour): a header per level, a blank line after each chunk
                  if (panel%contour%on .and. .not. series%no_contours) then
                     block
                        real(R8P), allocatable :: cx(:), cy(:), cz(:) !< Lines, NaN separated.
                        real(R8P), allocatable :: level(:)            !< Level of each chunk.
                        logical,   allocatable :: first(:)            !< First chunk of its level.
                        integer(I4P)           :: c                   !< Chunk counter.
                        integer(I4P)           :: r                   !< Row.
                        integer(I4P)           :: number_level        !< Level number.

                        call surface_contours(panel, series, d, cx, cy, cz, level, first)
                        r = 0_I4P
                        number_level = 0_I4P
                        do c = 1_I4P, size(level, kind=I4P)
                           if (first(c)) then
                              text = text//new_line('a')//'# Contour '//int_str(int(number_level, I8P))// &
                                     ', label: '//contour_label(panel%contour%format, level(c))//new_line('a')
                              number_level = number_level + 1_I4P
                           endif
                           do
                              r = r + 1_I4P
                              if (r > size(cx, kind=I4P)) exit
                              if (.not. ieee_is_finite(cx(r))) exit
                              text = text//number(cx(r), xfmt)//' '//number(cy(r), yfmt)//' '// &
                                     number(cz(r), zfmt)//' '//new_line('a')
                           enddo
                           text = text//new_line('a')
                        enddo
                     endblock
                  endif
                  isurf = isurf + 1_I4P
               enddo
            endassociate
         enddo
         n = 0_I4P
      endif
      do k = 1_I4P, n
         associate(series => panel%series(k))
            xfmt = axis_format(panel%xaxis%tics%format, panel%xaxis%time)
            yfmt = axis_format(panel%yaxis%tics%format, panel%yaxis%time)
            if (series%x2) xfmt = axis_format(panel%x2axis%tics%format, panel%x2axis%time)
            if (series%y2) yfmt = axis_format(panel%y2axis%tics%format, panel%y2axis%time)
            select case (series%style%with)
            case (WITH_LABELS)
               names = 'x y label type'
            case (WITH_YERRORBARS, WITH_YERRORLINES)
               names = 'x y ylow yhigh type'
            case (WITH_XERRORBARS, WITH_XERRORLINES, WITH_BOXES)
               names = 'x y xlow xhigh type'
            case (WITH_XYERRORBARS, WITH_XYERRORLINES)
               names = 'x y xlow xhigh ylow yhigh type'
            case default
               names = 'x y type'
               if (series%style%with == WITH_FILLEDCURVES .and. allocated(series%ylow)) names = 'x y1 y2 type'
            endselect
            if (self%table_markdown) then
               ! a Markdown table, through BARUCH: the title a paragraph, the header the names but `type`, numbers
               ! right aligned; titles and cells are text, escaped by BARUCH where Markdown would read them otherwise
               if (len_trim(series%title) > 0) call md%paragraph(trim(series%title))
               call md%begin_table_fields(names(1:len(names) - 5), ' ', &
                                          header_right(names(1:len(names) - 5)))
            else
               if (k > 1_I4P) text = text//new_line('a')//new_line('a')
               text = text//'# Curve '//int_str(int(k - 1_I4P, I8P))//' of '//int_str(int(n, I8P))//', '// &
                      int_str(int(size(series%x), I8P))//' points'//new_line('a')//'# Curve title: "'// &
                      series%title//'"'//new_line('a')//'# '//names//new_line('a')
            endif
            do p = 1_I4P, size(series%x, kind=I4P)
               ! a break between the blocks of a curve (x and y undefined): a blank line, as gnuplot's
               if (names /= 'x y label type' .and. ieee_is_nan(series%x(p)) .and. ieee_is_nan(series%y(p))) then
                  if (.not. self%table_markdown) text = text//new_line('a')
                  cycle
               endif
               row = number(series%x(p), xfmt)//sp//number(series%y(p), yfmt)
               ! a histogram: its own values, not the stacked tops (gnuplot)
               if (series%style%with == WITH_HISTOGRAMS .and. allocated(series%values)) then
                  if (p <= size(series%values, kind=I4P)) &
                     row = number(series%x(p), xfmt)//sp//number(series%values(p), yfmt)
               endif
               select case (names)
               case ('x y label type')
                  row = row//sp//quoted(trim(series%texts(p)))
               case ('x y ylow yhigh type')
                  row = row//sp//number(series%ylow(p), yfmt)//sp//number(series%yhigh(p), yfmt)
               case ('x y xlow xhigh type')
                  if (allocated(series%xlow) .and. series%style%with /= WITH_BOXES) then
                     row = row//sp//number(series%xlow(p), xfmt)//sp//number(series%xhigh(p), xfmt)
                  else
                     ! boxes: the abscissa twice, as gnuplot 6.0 tabulates them
                     row = row//sp//number(series%x(p), xfmt)//sp//number(series%x(p), xfmt)
                  endif
               case ('x y xlow xhigh ylow yhigh type')
                  row = row//sp//number(series%xlow(p), xfmt)//sp//number(series%xhigh(p), xfmt)//sp// &
                        number(series%ylow(p), yfmt)//sp//number(series%yhigh(p), yfmt)
               case ('x y1 y2 type')
                  row = row//sp//number(series%ylow(p), yfmt)
               endselect
               if (names /= 'x y label type') then
                  flag = 'i'
                  if (.not. (ieee_is_finite(series%x(p)) .and. ieee_is_finite(series%y(p)))) then
                     flag = 'u'
                  else
                     ! no merge of the axes: gfortran 16 frees their components twice
                     if (series%x2) then
                        if (outside(series%x(p), panel%x2axis)) flag = 'o'
                     elseif (outside(series%x(p), panel%xaxis)) then
                        flag = 'o'
                     endif
                     if (series%y2) then
                        if (outside(series%y(p), panel%y2axis)) flag = 'o'
                     elseif (outside(series%y(p), panel%yaxis)) then
                        flag = 'o'
                     endif
                  endif
                  if (.not. self%table_markdown) row = row//'  '//flag
               endif
               if (self%table_markdown) then
                  call md%row_fields(row, sp)
               else
                  text = text//row//new_line('a')
               endif
            enddo
         endassociate
      enddo
   endassociate
   ! the Markdown tables end with a blank line (BARUCH's writer, then foresight_markdown's)
   if (self%table_markdown) text = md%markdown()
   ! a blank line before and after the plot, two between its curves (a Markdown table ends with one)
   if (n > 0_I4P .and. .not. self%table_markdown) text = new_line('a')//text//new_line('a')
   if (is_datablock(self%table_file)) then
      call self%symbols%string_of(self%table_file, old, found)
      call self%symbols%set_string(self%table_file, old//text)
   elseif (len(text) == 0) then
      return
   elseif (self%table_file == '-') then
      ! the last newline ends the record
      write(output_unit, '(A)') text(1:len(text) - 1)
   else
      open(newunit=unit, file=self%table_file, position='append', action='write', iostat=iostat)
      if (iostat /= 0_I4P) then
         call fail('set table: cannot write "'//self%table_file//'"', iostat, iomsg)
         return
      endif
      write(unit, '(A)') text(1:len(text) - 1)
      close(unit)
   endif
   contains

      pure function header_right(heads) result(right)
      !< The alignment of each column of a plot's Markdown table, its names joined by blanks: numbers right aligned, a
      !< label column not aligned.
      character(len=*), intent(in) :: heads    !< Column names, joined by blanks.
      logical, allocatable         :: right(:) !< Right-aligned columns.
      integer(I4P)                 :: c, k     !< A character, a column.

      allocate(right(count([(heads(c:c) == ' ', c = 1_I4P, len(heads, kind=I4P))]) + 1))
      right = .true.
      k = 1_I4P
      do c = 1_I4P, len(heads, kind=I4P) - 4_I4P
         if (heads(c:c) == ' ') k = k + 1_I4P
         if (heads(c:c + 4_I4P) == 'label') right(k) = .false.
      enddo
      endfunction header_right

      pure function quoted(t) result(q)
      !< A label's text: quoted as gnuplot writes it, as it is in a Markdown table.
      character(len=*), intent(in)  :: t !< Text.
      character(len=:), allocatable :: q !< Field.

      if (sp == ' ') then
         q = '"'//t//'"'
      else
         q = t
      endif
      endfunction quoted

      pure function axis_format(format, time) result(f)
      !< The table format of an axis: its `set format`, `% h` if none or a time format.
      character(len=:), allocatable, intent(in) :: format !< Axis label format.
      logical,                       intent(in) :: time   !< A time axis.
      character(len=:), allocatable             :: f      !< Format.

      f = '% h'
      if (allocated(format)) then
         if (len(format) > 0 .and. .not. time) f = format
      endif
      endfunction axis_format

      pure function number(v, format) result(t)
      !< `v` in `format`, `NaN` if undefined (after a blank with the space flag, as a number would have).
      real(R8P),        intent(in)  :: v      !< Value.
      character(len=*), intent(in)  :: format !< Format.
      character(len=:), allocatable :: t      !< Text.
      character(len=:), allocatable :: sup    !< `%h` exponent.
      integer(I8P)                  :: mantissa !< Decimal mantissa.
      integer(I4P)                  :: e        !< Decimal exponent.
      integer(I4P)                  :: p        !< First non-blank character.
      integer(I4P)                  :: q        !< First blank after it.

      if (.not. ieee_is_finite(v)) then
         t = 'NaN'
         if (index(format, '% ') > 0) t = ' NaN'
         return
      endif
      call decimal_of(v, mantissa, e)
      call format_decimal(table_conversions(format), mantissa, e, t, sup)
      if (len(sup) > 0) t = t//'e'//sup
      ! a negative zero keeps its sign, as C's printf (x*y at y = 0 and x < 0): right before the digits, over the plus
      ! flag or a blank of the padding (space flag, width), else added (a left-justified field keeps its width)
      if (v == 0.0_R8P .and. sign(1.0_R8P, v) < 0.0_R8P .and. len_trim(t) > 0) then
         p = verify(t, ' ')
         if (t(p:p) == '+') then
            t(p:p) = '-'
         elseif (t(p:p) /= '-') then
            q = scan(t(p:), ' ')
            if (p > 1_I4P) then
               t(p - 1_I4P:p - 1_I4P) = '-'
            elseif (q > 0_I4P) then
               ! left-justified: a blank of the padding after the digits taken
               q = p + q - 1_I4P
               t = '-'//t(1:q - 1_I4P)//t(q + 1_I4P:)
            else
               t = '-'//t
            endif
         endif
      endif
      endfunction number

      pure function table_conversions(format) result(f)
      !< `format` with its `%h`/`%H` conversions as `%g`/`%G`: a table is plain text, as gnuplot 6.0 writes it.
      character(len=*), intent(in)  :: format !< Format.
      character(len=:), allocatable :: f      !< Table format.
      integer(I4P)                  :: i      !< Character counter.

      f = format
      i = 1_I4P
      do while (i < len(f, kind=I4P))
         if (f(i:i) == '%') then
            i = i + 1_I4P
            if (f(i:i) == '%') then
               i = i + 1_I4P
               cycle
            endif
            do while (i < len(f, kind=I4P) .and. scan(f(i:i), ' +-#0123456789.') > 0)
               i = i + 1_I4P
            enddo
            if (f(i:i) == 'h') f(i:i) = 'g'
            if (f(i:i) == 'H') f(i:i) = 'G'
         endif
         i = i + 1_I4P
      enddo
      endfunction table_conversions

      pure function outside(v, axis) result(yes)
      !< Whether `v` lies outside the fixed ends of `axis`.
      real(R8P),         intent(in) :: v    !< Value.
      type(axis_object), intent(in) :: axis !< Axis.
      logical                       :: yes  !< Outside.

      yes = .false.
      if (axis%min_fixed .and. axis%max_fixed) then
         yes = v < min(axis%min_user, axis%max_user) .or. v > max(axis%min_user, axis%max_user)
      elseif (axis%min_fixed) then
         yes = v < axis%min_user
      elseif (axis%max_fixed) then
         yes = v > axis%max_user
      endif
      endfunction outside
   endsubroutine write_table

endmodule foresight_script_plot_helpers
