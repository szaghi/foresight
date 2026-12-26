!< foresight_script_set_axes, `set` options for axes, ranges, ticks, labels, grid, borders and polar.
module foresight_script_set_axes
!< foresight_script_set_axes, `set` options for axes, ranges, ticks, labels, grid, borders and polar.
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
public :: set_axes_command

contains
   recursive subroutine set_axes_command(self, tokens, option, r_named, handled, iostat, iomsg)
   !< `set` options for axes, ranges, ticks, labels, grid, borders, margins, polar and links.
   class(script_state),           intent(inout) :: self      !< Interpreter.
   type(token_object),            intent(in)    :: tokens(:) !< Option tokens.
   character(len=*),              intent(in)    :: option    !< Option word.
   logical,                       intent(in)    :: r_named   !< Option names r axis alone.
   logical,                       intent(out)   :: handled   !< Whether option was handled.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   character(len=:), allocatable                :: text      !< String argument.
   integer(I4P)                                 :: i         !< Token counter.
   integer(I4P)                                 :: k         !< Counter.
   integer(I4P)                                 :: last      !< Last token.

   handled = .true.
   iostat = 0_I4P
   iomsg = ''
   if (keyword(option, 'title', 3_I4P)) then
      call title_option
   elseif (option == 'caption') then
      ! foresight's `set caption "text"`: the figure's caption for a document (`save`'s info), not drawn
      if (.not. string_argument(self, tokens, text, iostat, iomsg)) return
      call self%figure%set_caption(text)
   elseif (keyword(option, 'xlabel', 2_I4P)) then
      if (.not. axis_label(1_I4P)) return
      call self%figure%set_xlabel(text)
   elseif (keyword(option, 'ylabel', 2_I4P)) then
      if (.not. axis_label(2_I4P)) return
      call self%figure%set_ylabel(text)
   elseif (keyword(option, 'y2label', 3_I4P)) then
      if (.not. axis_label(3_I4P)) return
      call self%figure%set_y2label(text)
   elseif (keyword(option, 'x2label', 3_I4P)) then
      if (.not. axis_label(4_I4P)) return
      call self%figure%set_x2label(text)
   elseif (keyword(option, 'rlabel', 3_I4P)) then
      ! gnuplot `set rlabel`: over the radial axis of polar plots
      if (.not. axis_label(5_I4P)) return
      self%figure%panels(self%figure%current)%raxis%label = text
   elseif (is_word(option, 'xdata ydata y2data x2data xda yda y2da x2da xdat ydat y2dat x2dat')) then
      ! `set xdata time`: the x data are times read with the timefmt, the axis ticked and labelled as times
      if (size(tokens) > 2) then
         call fail('set '//option//': time or nothing expected', iostat, iomsg)
         return
      endif
      text = ''
      if (size(tokens) == 2) then
         if (.not. keyword(tokens(2)%text, 'time', 1_I4P)) then
            call fail('set '//option//': time or nothing expected, found "'//tokens(2)%text//'"', iostat, iomsg)
            return
         endif
         text = 'time'
      endif
      call set_time_data(self, option, len(text) > 0)
   elseif (option == 'offset' .or. option == 'offsets') then
      call offsets_option
   elseif (keyword(option, 'clip', 2_I4P)) then
      ! gnuplot `set clip [points|one|two|radial]`: bare, the points
      if (.not. clip_words(self%figure%panels(self%figure%current), tokens, .true., iostat, iomsg)) return
   elseif (keyword(option, 'timefmt', 5_I4P)) then
      if (.not. string_argument(self, tokens, text, iostat, iomsg)) return
      if (len(text) == 0) text = '%d/%m/%y,%H:%M'
      self%timefmt = text
      self%symbols%timefmt = text
      call self%figure%set_timefmt(text)
   elseif (keyword(option, 'xrange', 2_I4P)) then
      associate(axis => self%figure%panels(self%figure%current)%xaxis)
         call set_range(axis%min_fixed, axis%min_user, axis%max_fixed, axis%max_user, tight=axis%noextend, &
                        reverse=axis%reverse, bounded=axis%bounded, limits=axis%limits)
      endassociate
   elseif (keyword(option, 'yrange', 2_I4P)) then
      associate(axis => self%figure%panels(self%figure%current)%yaxis)
         call set_range(axis%min_fixed, axis%min_user, axis%max_fixed, axis%max_user, tight=axis%noextend, &
                        reverse=axis%reverse, bounded=axis%bounded, limits=axis%limits)
      endassociate
   elseif (keyword(option, 'y2range', 3_I4P)) then
      associate(axis => self%figure%panels(self%figure%current)%y2axis)
         call set_range(axis%min_fixed, axis%min_user, axis%max_fixed, axis%max_user, tight=axis%noextend, &
                        reverse=axis%reverse, bounded=axis%bounded, limits=axis%limits)
      endassociate
   elseif (keyword(option, 'x2range', 3_I4P)) then
      associate(axis => self%figure%panels(self%figure%current)%x2axis)
         call set_range(axis%min_fixed, axis%min_user, axis%max_fixed, axis%max_user, tight=axis%noextend, &
                        reverse=axis%reverse, bounded=axis%bounded, limits=axis%limits)
      endassociate
   elseif (keyword(option, 'logscale', 3_I4P) .and. r_named) then
      ! gnuplot `set logscale r [10]`: the radial axis of the polar panels
      if (size(tokens) > 3) then
         call fail('set logscale r: a base 10 at most is expected', iostat, iomsg)
         return
      endif
      if (size(tokens) == 3) then
         if (tokens(3)%text /= '10') then
            call fail('set logscale r: log bases other than 10 are not supported', iostat, iomsg)
            return
         endif
      endif
      self%figure%panels(self%figure%current)%raxis%log = .true.
   elseif (keyword(option, 'logscale', 3_I4P)) then
      ! the z axis (splot's) apart from the others
      if (size(tokens) >= 2) then
         if (index(tokens(2)%text, 'z') > 0 .and. tokens(2)%kind == TOKEN_WORD) then
            self%figure%panels(self%figure%current)%zaxis%log = .true.
            if (len(tokens(2)%text) == 1) then
               if (size(tokens) >= 3) then
                  if (tokens(3)%text /= '10' .or. size(tokens) > 3) then
                     call fail('logscale: only base 10 is supported', iostat, iomsg)
                     return
                  endif
               endif
               return
            endif
            block
               type(token_object), allocatable :: rest(:) !< The other axes.

               rest = tokens
               rest(2)%text = rest(2)%text(1:index(rest(2)%text, 'z') - 1)//rest(2)%text(index(rest(2)%text, 'z') + 1:)
               if (.not. axes_argument(rest, text, iostat, iomsg)) return
            endblock
            call self%figure%set_logscale(text)
            return
         endif
      else
         self%figure%panels(self%figure%current)%zaxis%log = .true.
      endif
      if (.not. axes_argument(tokens, text, iostat, iomsg)) return
      call self%figure%set_logscale(text)
   elseif (keyword(option, 'grid', 2_I4P)) then
      call grid_option
   elseif (keyword(option, 'spiderplot', 3_I4P)) then
      if (.not. no_more(tokens, 2_I4P, iostat, iomsg)) return
      ! as gnuplot: spider plot coordinates and data style
      call self%figure%set_spiderplot(.true.)
      self%data_style = 'spiderplot'
   elseif (option == 'paxis') then
      call paxis_option
   elseif (keyword(option, 'polar', 3_I4P)) then
      if (size(tokens) >= 2) then
         if (tokens(2)%text == 'grid') then
            call polar_grid_option
            if (iostat /= 0_I4P) return
         elseif (.not. no_more(tokens, 2_I4P, iostat, iomsg)) then
            return
         endif
      endif
      associate(panel => self%figure%panels(self%figure%current))
         if (allocated(panel%series)) then
            if (.not. all(polar_series(panel%series))) then
               call fail('set polar: '//POLAR_STYLES, iostat, iomsg)
               return
            endif
         endif
      endassociate
      call self%figure%set_polar(.true.)
   elseif (keyword(option, 'angles', 2_I4P)) then
      if (size(tokens) == 2) then
         if (keyword(tokens(2)%text, 'degrees', 1_I4P)) then
            call self%figure%set_angles('degrees')
            return
         elseif (keyword(tokens(2)%text, 'radians', 1_I4P)) then
            call self%figure%set_angles('radians')
            return
         endif
      endif
      call fail('set angles: degrees or radians expected', iostat, iomsg)
   elseif (option == 'theta') then
      call theta_option
   elseif (keyword(option, 'rrange', 2_I4P)) then
      associate(axis => self%figure%panels(self%figure%current)%raxis)
         call set_range(axis%min_fixed, axis%min_user, axis%max_fixed, axis%max_user, tight=axis%noextend)
         if (iostat == 0_I4P .and. axis%min_fixed .and. axis%max_fixed) then
            ! [90:0]: a reversed r axis, as gnuplot (not on a log r axis)
            if (axis%max_user == axis%min_user) call fail('set rrange: an empty range', iostat, iomsg)
         endif
      endassociate
   elseif (keyword(option, 'trange', 2_I4P)) then
      associate(axis => self%figure%panels(self%figure%current)%taxis)
         call set_range(axis%min_fixed, axis%min_user, axis%max_fixed, axis%max_user)
      endassociate
   elseif (keyword(option, 'rtics', 3_I4P)) then
      call tics_option(self%figure%panels(self%figure%current)%raxis%tics)
   elseif (keyword(option, 'ttics', 3_I4P)) then
      call ttics_option
   elseif (keyword(option, 'raxis', 3_I4P)) then
      if (.not. no_more(tokens, 2_I4P, iostat, iomsg)) return
      call self%figure%set_raxis(.true.)
   elseif (keyword(option, 'border', 3_I4P)) then
      call border_option
   elseif (option == 'link') then
      call link_option
   elseif (keyword(option, 'nonlinear', 4_I4P)) then
      call nonlinear_option
   elseif (keyword(option, 'cbrange', 3_I4P)) then
      associate(axis => self%figure%panels(self%figure%current)%cbaxis)
         call set_range(axis%min_fixed, axis%min_user, axis%max_fixed, axis%max_user, tight=axis%noextend, &
                        reverse=axis%reverse, bounded=axis%bounded, limits=axis%limits)
      endassociate
   elseif (keyword(option, 'cblabel', 3_I4P)) then
      ! `set cblabel "text" [offset X,Y] [font F] [tc COLOR] [rotate|norotate] [noenhanced]`, as the axis labels
      ! (no associate name here: axis_label updates the panel through self)
      self%figure%panels(self%figure%current)%label_font(7) = self%figure%panels(self%figure%current)%cblabel_font
      if (.not. axis_label(7_I4P)) return
      self%figure%panels(self%figure%current)%cblabel_font = self%figure%panels(self%figure%current)%label_font(7)
      call self%figure%set_cblabel(text)
   elseif (is_word(option, 'lmargin rmargin tmargin bmargin lmar rmar tmar bmar lmarg rmarg tmarg bmarg')) then
      ! set lmargin [[at screen] N]: characters, or the border at a page fraction; bare or negative, computed
      i = 1_I4P
      if (.not. margin_value(option(1:1))) return
      if (i < size(tokens, kind=I4P)) then
         call fail('set '//option//': [at screen] N expected', iostat, iomsg)
         return
      endif
   elseif (keyword(option, 'margins', 4_I4P)) then
      ! set margins L, R, B, T (gnuplot's order), each [at screen] N
      i = 1_I4P
      do k = 1_I4P, 4_I4P
         if (.not. margin_value('lrbt'(k:k))) return
         if (k < 4_I4P) then
            i = i + 1_I4P
            if (i > size(tokens, kind=I4P)) then
               call fail('set margins: L, R, B, T expected', iostat, iomsg)
               return
            endif
            if (tokens(i)%kind /= TOKEN_COMMA) then
               call fail('set margins: L, R, B, T expected', iostat, iomsg)
               return
            endif
         endif
      enddo
      if (i < size(tokens, kind=I4P)) then
         call fail('set margins: L, R, B, T expected', iostat, iomsg)
         return
      endif
   elseif (keyword(option, 'autoscale', 4_I4P)) then
      call autoscale_option
   elseif (keyword(option, 'zeroaxis', 4_I4P)) then
      call zeroaxis_option('x y')
   elseif (keyword(option, 'xzeroaxis', 5_I4P)) then
      call zeroaxis_option('x')
   elseif (keyword(option, 'yzeroaxis', 5_I4P)) then
      call zeroaxis_option('y')
   elseif (keyword(option, 'x2zeroaxis', 6_I4P)) then
      call zeroaxis_option('x2')
   elseif (keyword(option, 'y2zeroaxis', 6_I4P)) then
      call zeroaxis_option('y2')
   elseif (keyword(option, 'ticscale', 5_I4P)) then
      ! gnuplot's old form of set tics scale
      call all_tics_option(scale_only=.true.)
   elseif (keyword(option, 'tics', 3_I4P)) then
      call all_tics_option(scale_only=.false.)
   elseif (is_word(option, 'xtics xtic ytics ytic ztics ztic x2tics x2tic y2tics y2tic cbtics cbtic') .and. &
           tics_add_after()) then
      ! `set xtics START,INCR,END ... add (LIST)`: the ticks, then the list added (gnuplot's one command)
      block
         integer(I4P) :: k !< The `add` token.

         do k = 3_I4P, size(tokens, kind=I4P) - 1_I4P
            if (tokens(k)%text == 'add' .and. tokens(k + 1_I4P)%text(1:min(1, len(tokens(k + 1_I4P)%text))) == '(') &
               exit
         enddo
         call self%set_command([tokens(1:k - 1_I4P), tokens(k + 2_I4P:)], iostat, iomsg)
         if (iostat == 0_I4P) call self%set_command([tokens(1), tokens(k:k + 1_I4P)], iostat, iomsg)
      endblock
   elseif (keyword(option, 'xtics', 3_I4P)) then
      call tics_option(self%figure%panels(self%figure%current)%xaxis%tics)
   elseif (keyword(option, 'ytics', 3_I4P)) then
      call tics_option(self%figure%panels(self%figure%current)%yaxis%tics)
   elseif (keyword(option, 'y2tics', 4_I4P)) then
      call tics_option(self%figure%panels(self%figure%current)%y2axis%tics)
   elseif (keyword(option, 'x2tics', 4_I4P)) then
      call tics_option(self%figure%panels(self%figure%current)%x2axis%tics)
   elseif (keyword(option, 'cbtics', 4_I4P)) then
      call tics_option(self%figure%panels(self%figure%current)%cbaxis%tics)
   elseif (keyword(option, 'mxtics', 3_I4P)) then
      call minor_option(self%figure%panels(self%figure%current)%xaxis%tics)
   elseif (keyword(option, 'mytics', 3_I4P)) then
      call minor_option(self%figure%panels(self%figure%current)%yaxis%tics)
   elseif (keyword(option, 'my2tics', 4_I4P)) then
      call minor_option(self%figure%panels(self%figure%current)%y2axis%tics)
   elseif (keyword(option, 'mx2tics', 4_I4P)) then
      call minor_option(self%figure%panels(self%figure%current)%x2axis%tics)
   elseif (keyword(option, 'mcbtics', 4_I4P)) then
      call minor_option(self%figure%panels(self%figure%current)%cbaxis%tics)
   elseif (keyword(option, 'format', 3_I4P)) then
      call format_option
   elseif (keyword(option, 'origin', 2_I4P)) then
      call pair_option([0.0_R8P, 0.0_R8P], tokens)
   elseif (keyword(option, 'size', 2_I4P)) then
      call size_option
   elseif (option == 'isotropic') then
      ! gnuplot 6.0 `set isotropic`: equal unit lengths on x and y, `set size ratio -1` in 2D
      if (.not. no_more(tokens, 2_I4P, iostat, iomsg)) return
      call self%figure%set_size(ratio=-1.0_R8P)
   elseif (keyword(option, 'zrange', 2_I4P)) then
      associate(axis => self%figure%panels(self%figure%current)%zaxis)
         call set_range(axis%min_fixed, axis%min_user, axis%max_fixed, axis%max_user, tight=axis%noextend, &
                        reverse=axis%reverse, bounded=axis%bounded, limits=axis%limits)
      endassociate
   elseif (keyword(option, 'zlabel', 2_I4P)) then
      if (.not. axis_label(6_I4P)) return
      self%figure%panels(self%figure%current)%zaxis%label = text
   elseif (keyword(option, 'ztics', 3_I4P)) then
      call tics_option(self%figure%panels(self%figure%current)%zaxis%tics)
   elseif (keyword(option, 'mztics', 3_I4P)) then
      call minor_option(self%figure%panels(self%figure%current)%zaxis%tics)
   elseif (keyword(option, 'zzeroaxis', 5_I4P)) then
      ! the z zero axis of the 3D views (its line options read)
      i = 1_I4P
      do while (i < size(tokens, kind=I4P))
         i = i + 1_I4P
         if (tokens(i)%kind /= TOKEN_WORD .or. .not. is_line_option(tokens(i)%text)) then
            call fail('set zzeroaxis: unsupported option "'//tokens(i)%text//'" (lt, lc, lw, dt)', iostat, iomsg)
            return
         endif
         i = i + 1_I4P
         if (i < size(tokens, kind=I4P)) then
            if (tokens(i)%text == 'rgb' .or. tokens(i)%text == 'rgbcolor') i = i + 1_I4P
         endif
      enddo
      self%figure%panels(self%figure%current)%view3d%zzeroaxis = .true.
   elseif (keyword(option, 'urange', 2_I4P) .or. keyword(option, 'vrange', 2_I4P)) then
      ! u and v the ranges of the `'++'` pseudo-file
      block
         logical   :: fixed(2) !< Bound given.
         real(R8P) :: bound(2) !< Bounds.
         integer(I4P) :: c     !< Column: 1 u, 2 v.

         call set_range(fixed(1), bound(1), fixed(2), bound(2))
         if (iostat == 0_I4P) then
            c = merge(1_I4P, 2_I4P, option(1:1) == 'u')
            if (fixed(1)) self%uv_range(1, c) = bound(1)
            if (fixed(2)) self%uv_range(2, c) = bound(2)
         endif
      endblock
   elseif (keyword(option, 'mttics', 3_I4P)) then
      call minor_option(self%figure%panels(self%figure%current)%ttics)
   else
      handled = .false.
   endif
   contains
      subroutine set_range(min_fixed, min_user, max_fixed, max_user, tight, reverse, bounded, limits)
      !< Parse `[[min:max]] [noextend|extend] [reverse|noreverse] [nowriteback]`: `*` or an empty end autoscales it, `[]`
      !< or no range keeps both; `noextend` keeps autoscaled ends at the data (`tight`), `reverse` reverses an axis with
      !< an autoscaled end, as gnuplot; `lb<*<ub` an autoscaled end within limits (`bounded`, `limits`).
      logical,   intent(inout)           :: min_fixed !< Start fixed.
      real(R8P), intent(inout)           :: min_user  !< Start value.
      logical,   intent(inout)           :: max_fixed !< End fixed.
      real(R8P), intent(inout)           :: max_user  !< End value.
      logical,   intent(inout), optional :: tight     !< Autoscaled ends not extended to the ticks.
      logical,   intent(inout), optional :: reverse   !< Reversed with an autoscaled end.
      logical,   intent(inout), optional :: bounded(2, 2) !< Limits of the autoscaled ends given (end, lower|upper).
      real(R8P), intent(inout), optional :: limits(2, 2)  !< Those limits.
      integer(I4P)                       :: colon     !< Separator position.
      integer(I4P)                       :: k         !< Option counter.
      integer(I4P)                       :: first     !< First option token.

      if (size(tokens) < 2) then
         call fail('set '//option//': [min:max] expected', iostat, iomsg)
         return
      endif
      first = merge(3_I4P, 2_I4P, tokens(2)%kind == TOKEN_RANGE)
      do k = first, size(tokens, kind=I4P)
         select case (tokens(k)%text)
         case ('noextend', 'extend')
            if (.not. present(tight)) then
               call fail('set '//option//': '//tokens(k)%text//' applies to x, y, x2, y2, r and cb', iostat, iomsg)
               return
            endif
            tight = tokens(k)%text == 'noextend'
         case ('reverse', 'noreverse')
            if (present(reverse)) then
               reverse = tokens(k)%text == 'reverse'
            elseif (tokens(k)%text == 'reverse') then
               call fail('set '//option//': reverse applies to x, y, x2, y2 and cb', iostat, iomsg)
               return
            endif
         case ('nowriteback', 'writeback')
            ! the range kept by an autoscaled plot: foresight's ranges are not written back
            continue
         case default
            call fail('set '//option//': unsupported option "'//tokens(k)%text//'" (noextend, extend, reverse, '// &
                      'noreverse, [no]writeback)', iostat, iomsg)
            return
         endselect
      enddo
      if (first == 2_I4P) return
      if (tokens(2)%kind == TOKEN_RANGE .and. len_trim(tokens(2)%text) == 0) then
         ! `[]` keeps the range and forgets the limits of its ends, as gnuplot's load_range
         if (present(bounded)) bounded = .false.
         return
      endif
      colon = top_colon(tokens(2)%text)
      if (tokens(2)%kind /= TOKEN_RANGE .or. colon == 0_I4P) then
         call fail('set '//option//': [min:max] expected', iostat, iomsg)
         return
      endif
      call range_end(tokens(2)%text(1:colon - 1_I4P), min_fixed, min_user, 1_I4P, bounded, limits)
      if (iostat /= 0_I4P) return
      call range_end(tokens(2)%text(colon + 1_I4P:), max_fixed, max_user, 2_I4P, bounded, limits)
      endsubroutine set_range

      subroutine range_end(text, fixed, value, e, bounded, limits)
      !< One range end (`e` 1 the start, 2 the end): empty keeps the end as it is (fixed or autoscaled, as gnuplot 6.0:
      !< `set xrange [2:5]; set xrange [:10]` is [2:10]), `*` autoscales, `lb<*`, `*<ub`, `lb<*<ub` autoscales within
      !< limits (`bounded`, `limits`), else a number or a constant expression (`2*pi`, user variables).
      character(len=*), intent(in)              :: text  !< End text.
      logical,          intent(inout)           :: fixed !< End fixed.
      real(R8P),        intent(inout)           :: value !< End value.
      integer(I4P),     intent(in)              :: e     !< End.
      logical,          intent(inout), optional :: bounded(2, 2) !< Limits given (end, lower|upper).
      real(R8P),        intent(inout), optional :: limits(2, 2)  !< Limits.
      character(len=:), allocatable   :: rest  !< Text after the star.
      integer(I4P)                    :: star  !< The star.
      real(R8P)                       :: v     !< Parsed value.

      ! an empty end keeps the end and its limits (probed: gnuplot 6.0 keeps a set value); a given one decides them
      if (len_trim(text) == 0) return
      if (present(bounded)) bounded(e, :) = .false.
      if (trim(adjustl(text)) == '*') then
         fixed = .false.
         return
      endif
      star = index(text, '*', kind=I4P)
      if (star > 0_I4P .and. index(text, '<') > 0) then
         ! gnuplot's limits: the star the autoscaled end, a `<` on each side of it
         if (.not. present(bounded)) then
            call fail('set '//option//': limits of an autoscaled end apply to x, y, x2, y2 and cb', iostat, iomsg)
            return
         endif
         if (star > 1_I4P) then
            if (text(star - 1_I4P:star - 1_I4P) /= '<' .or. len_trim(text(1:star - 2_I4P)) == 0) then
               call fail('set '//option//': LIMIT<*<LIMIT expected, found "'//text//'"', iostat, iomsg)
               return
            endif
            call range_value(self, trim(adjustl(text(1:star - 2_I4P))), v, iostat, iomsg)
            if (iostat /= 0_I4P) then
               iomsg = 'set '//option//': '//iomsg
               return
            endif
            bounded(e, 1) = .true.
            limits(e, 1) = v
         endif
         rest = trim(adjustl(text(star + 1_I4P:)))
         if (len(rest) > 0) then
            if (rest(1:1) /= '<' .or. len_trim(rest) < 2) then
               call fail('set '//option//': LIMIT<*<LIMIT expected, found "'//text//'"', iostat, iomsg)
               return
            endif
            call range_value(self, trim(adjustl(rest(2:))), v, iostat, iomsg)
            if (iostat /= 0_I4P) then
               iomsg = 'set '//option//': '//iomsg
               return
            endif
            bounded(e, 2) = .true.
            limits(e, 2) = v
         endif
         fixed = .false.
         return
      endif
      call range_value(self, trim(adjustl(text)), v, iostat, iomsg)
      if (iostat /= 0_I4P) then
         iomsg = 'set '//option//': '//iomsg
         return
      endif
      fixed = .true.
      value = v
      endsubroutine range_end


      subroutine offsets_option
      !< gnuplot `set offsets [graph] L, [graph] R, [graph] T, [graph] B`: the autoscaled ends of x and y moved out, in
      !< axis units (`first`) or fractions of the range (`graph`); missing ones are 0.
      real(R8P) :: v(4)     !< Left, right, top, bottom.
      logical   :: graph(4) !< In graph fractions.
      integer(I4P) :: k     !< Offset counter.

      v = 0.0_R8P
      graph = .false.
      i = 1_I4P
      do k = 1_I4P, 4_I4P
         if (i >= size(tokens, kind=I4P)) exit
         if (tokens(i + 1_I4P)%kind == TOKEN_WORD .and. is_word(tokens(i + 1_I4P)%text, 'graph first')) then
            graph(k) = tokens(i + 1_I4P)%text == 'graph'
            i = i + 1_I4P
         endif
         if (.not. next_real(tokens, i, v(k), iostat, iomsg, self%symbols, host=self)) then
            iomsg = 'set offsets: '//iomsg
            return
         endif
         if (i < size(tokens, kind=I4P)) then
            if (tokens(i + 1_I4P)%kind /= TOKEN_COMMA) then
               call fail('set offsets: "," expected, found "'//tokens(i + 1_I4P)%text//'"', iostat, iomsg)
               return
            endif
            i = i + 1_I4P
         endif
      enddo
      if (i < size(tokens, kind=I4P)) then
         call fail('set offsets: four offsets at most: left, right, top, bottom', iostat, iomsg)
         return
      endif
      associate(panel => self%figure%panels(self%figure%current))
         panel%xaxis%offset = [v(1), v(2)]
         panel%xaxis%offset_graph = [graph(1), graph(2)]
         panel%yaxis%offset = [v(4), v(3)]
         panel%yaxis%offset_graph = [graph(4), graph(3)]
      endassociate
      endsubroutine offsets_option

      function axis_label(axis) result(ok)
      !< `set xlabel ["text"] [offset X[,Y]] [font F] [tc COLOR] [rotate ...|norotate] [left|right|center]
      !< [noenhanced|enhanced]` (and ylabel, y2label, x2label: `axis` 1 to 4): the text, shifted by characters (x right,
      !< y up), in its color, and whether it is read as it is, not as enhanced text. The font, the rotation and the
      !< justification are read and ignored, as one font and the axis' own layout are foresight's.
      integer(I4P), intent(in)      :: axis   !< Axis: 1 x, 2 y, 3 y2, 4 x2, 5 r, 6 z, 7 cb.
      logical                       :: ok     !< Success.
      character(len=*), parameter   :: WORDS = 'offset font tc textcolor textc textco textcol textcolo rotate norotate '// &
                                               'left right center centre noenhanced noenh enhanced enh boxed noboxed' !< Options.
      real(R8P)                     :: offset(2) !< Shift [characters].
      real(R8P)                     :: z      !< gnuplot's z offset, ignored.
      character(len=24)             :: color  !< Color.
      logical                       :: plain  !< `noenhanced`: the label as it is.
      type(font_object)             :: font   !< Font.
      integer(I4P)                  :: j      !< First option token.
      integer(I4P)                  :: k      !< Token counter.

      j = size(tokens, kind=I4P) + 1_I4P
      do k = 2_I4P, size(tokens, kind=I4P)
         if (tokens(k)%kind /= TOKEN_WORD) cycle
         if (is_word(tokens(k)%text, WORDS)) then
            j = k
            exit
         endif
      enddo
      ok = string_argument(self, tokens(1:j - 1_I4P), text, iostat, iomsg)
      if (.not. ok) return
      ! options alone (`set xlabel offset 0,1.5 boxed`): the text kept, as gnuplot
      if (j == 2_I4P .and. size(tokens) > 1) then
         associate(panel => self%figure%panels(self%figure%current))
            select case (axis)
            case (1_I4P)
               if (allocated(panel%xaxis%label)) text = panel%xaxis%label
            case (2_I4P)
               if (allocated(panel%yaxis%label)) text = panel%yaxis%label
            case (3_I4P)
               if (allocated(panel%y2axis%label)) text = panel%y2axis%label
            case (4_I4P)
               if (allocated(panel%x2axis%label)) text = panel%x2axis%label
            case (6_I4P)
               if (allocated(panel%zaxis%label)) text = panel%zaxis%label
            case (7_I4P)
               if (allocated(panel%cbaxis%label)) text = panel%cbaxis%label
            case default
               if (allocated(panel%raxis%label)) text = panel%raxis%label
            endselect
         endassociate
      endif
      ok = .false.
      plain = .false.
      offset = self%figure%panels(self%figure%current)%label_offset(:, axis)
      color = self%figure%panels(self%figure%current)%label_color(axis)
      font = self%figure%panels(self%figure%current)%label_font(axis)
      k = j
      do while (k <= size(tokens, kind=I4P))
         select case (tokens(k)%text)
         case ('offset')
            if (k < size(tokens, kind=I4P)) then
               if (is_word(tokens(k + 1_I4P)%text, 'character char')) k = k + 1_I4P
            endif
            if (.not. next_real(tokens, k, offset(1), iostat, iomsg, self%symbols, host=self)) return
            offset(2) = 0.0_R8P
            if (k < size(tokens, kind=I4P)) then
               if (tokens(k + 1_I4P)%kind == TOKEN_COMMA) then
                  k = k + 1_I4P
                  if (.not. next_real(tokens, k, offset(2), iostat, iomsg, self%symbols, host=self)) return
                  ! a third (z) offset is gnuplot's 3D one
                  if (k < size(tokens, kind=I4P)) then
                     if (tokens(k + 1_I4P)%kind == TOKEN_COMMA) then
                        k = k + 1_I4P
                        if (.not. next_real(tokens, k, z, iostat, iomsg, self%symbols, host=self)) return
                     endif
                  endif
               endif
            endif
         case ('font')
            if (.not. font_spec(self, tokens, k, font, iostat, iomsg)) then
               iomsg = 'set '//tokens(1)%text//': '//iomsg
               return
            endif
         case ('tc', 'textcolor', 'textc', 'textco', 'textcol', 'textcolo')
            if (.not. text_color(self, tokens, k, color, iostat, iomsg)) then
               iomsg = 'set '//tokens(1)%text//': '//iomsg
               return
            endif
         case ('rotate')
            ! rotate parallel, rotate by A; the color box label vertical (its default); kept for the 3D views
            associate(panel => self%figure%panels(self%figure%current))
               if (axis == 7_I4P) panel%cblabel_norotate = .false.
               panel%label_rotated(axis) = .true.
               panel%label_rotate(axis) = 90.0_R8P
               panel%label_parallel(axis) = .false.
               if (k < size(tokens, kind=I4P)) then
                  if (tokens(k + 1_I4P)%text == 'parallel') then
                     k = k + 1_I4P
                     panel%label_parallel(axis) = .true.
                  elseif (tokens(k + 1_I4P)%text == 'by') then
                     k = k + 1_I4P
                     if (.not. next_real(tokens, k, panel%label_rotate(axis), iostat, iomsg, self%symbols, host=self)) then
                        iomsg = 'set '//tokens(1)%text//': rotate by: '//iomsg
                        return
                     endif
                  endif
               endif
            endassociate
         case ('norotate')
            ! the color box label horizontal
            associate(panel => self%figure%panels(self%figure%current))
               if (axis == 7_I4P) panel%cblabel_norotate = .true.
               panel%label_rotated(axis) = .true.
               panel%label_rotate(axis) = 0.0_R8P
               panel%label_parallel(axis) = .false.
            endassociate
         case ('left', 'right', 'center', 'centre')
         case ('noenhanced', 'noenh')
            plain = .true.
         case ('enhanced', 'enh')
            plain = .false.
         case ('boxed')
            ! on the background (gnuplot's text box, `set style textbox`)
            associate(panel => self%figure%panels(self%figure%current))
               panel%label_boxed = ibset(panel%label_boxed, axis - 1_I4P)
            endassociate
         case ('noboxed')
            associate(panel => self%figure%panels(self%figure%current))
               panel%label_boxed = ibclr(panel%label_boxed, axis - 1_I4P)
            endassociate
         case default
            call fail('set '//tokens(1)%text//': unexpected "'//tokens(k)%text//'" (offset, font, tc, rotate, '// &
                      'noenhanced, boxed)', iostat, iomsg)
            return
         endselect
         k = k + 1_I4P
      enddo
      self%figure%panels(self%figure%current)%label_plain(axis) = plain
      self%figure%panels(self%figure%current)%label_offset(:, axis) = offset
      self%figure%panels(self%figure%current)%label_color(axis) = color
      self%figure%panels(self%figure%current)%label_font(axis) = font
      ok = .true.
      endfunction axis_label

      subroutine title_option
      !< `set title ["text"] [offset X,Y] [font "f"] [left|center|right] [tc COLOR] [noenhanced] [enhanced]`: the text,
      !< shifted by characters (x right, y up), justified about the centre (gnuplot's), in its color; `font` is read and
      !< ignored (one font in foresight); `noenhanced` writes it as it is, not enhanced text.
      real(R8P) :: offset(2) !< Shift [characters].
      character(len=9) :: systems(2) !< Its coordinate systems.
      integer(I4P) :: j      !< First option token.
      logical   :: plain     !< `noenhanced`: the title as it is.
      character(len=6)  :: anchor !< Justification.
      character(len=24) :: color  !< Color.
      logical           :: boxed  !< `boxed`.
      logical           :: more   !< A second offset coordinate.

      j = size(tokens, kind=I4P) + 1_I4P
      do i = 2_I4P, size(tokens, kind=I4P)
         if (tokens(i)%kind /= TOKEN_WORD) cycle
         if (is_word(tokens(i)%text, 'offset font noenhanced noenh enhanced enh left right center centre tc '// &
                     'textcolor textc textco textcol textcolo boxed noboxed')) then
            j = i
            exit
         endif
      enddo
      if (j == 2_I4P) then
         ! options alone (`set title offset 0,-2`): the text kept, as gnuplot
         text = ''
         if (allocated(self%figure%panels(self%figure%current)%title)) text = self%figure%panels(self%figure%current)%title
      elseif (.not. string_argument(self, tokens(1:j - 1_I4P), text, iostat, iomsg)) then
         return
      endif
      offset = self%figure%panels(self%figure%current)%title_offset
      systems = self%figure%panels(self%figure%current)%title_offset_system
      anchor = self%figure%panels(self%figure%current)%title_anchor
      color = self%figure%panels(self%figure%current)%title_color
      boxed = .false.
      ! noenhanced kept by a later `set title "text"`, as gnuplot
      plain = self%figure%panels(self%figure%current)%title_plain
      i = j
      do while (i <= size(tokens, kind=I4P))
         select case (tokens(i)%text)
         case ('offset')
            ! X,Y each in its system: character (the default), graph or screen (gnuplot's position)
            systems = 'character'
            if (i < size(tokens, kind=I4P)) then
               if (is_word(tokens(i + 1_I4P)%text, 'character char graph screen')) then
                  i = i + 1_I4P
                  systems(1) = tokens(i)%text
                  if (tokens(i)%text == 'char') systems(1) = 'character'
               endif
            endif
            if (.not. next_real(tokens, i, offset(1), iostat, iomsg, self%symbols, host=self)) return
            ! the second coordinate in the first's system unless given (gnuplot's get_position_type); without it 0
            systems(2) = systems(1)
            offset(2) = 0.0_R8P
            more = i < size(tokens, kind=I4P)
            if (more) more = tokens(i + 1_I4P)%kind == TOKEN_COMMA
            if (more) then
               i = i + 1_I4P
               if (i < size(tokens, kind=I4P)) then
                  if (is_word(tokens(i + 1_I4P)%text, 'character char graph screen')) then
                     i = i + 1_I4P
                     systems(2) = tokens(i)%text
                     if (tokens(i)%text == 'char') systems(2) = 'character'
                  endif
               endif
               if (.not. next_real(tokens, i, offset(2), iostat, iomsg, self%symbols, host=self)) return
            endif
         case ('font')
            if (.not. font_spec(self, tokens, i, self%figure%panels(self%figure%current)%title_font, iostat, iomsg)) then
               iomsg = 'set title: '//iomsg
               return
            endif
         case ('noenhanced', 'noenh')
            plain = .true.
         case ('enhanced', 'enh')
            plain = .false.
         case ('left')
            anchor = 'start'
         case ('right')
            anchor = 'end'
         case ('center', 'centre')
            anchor = 'middle'
         case ('tc', 'textcolor', 'textc', 'textco', 'textcol', 'textcolo')
            if (.not. text_color(self, tokens, i, color, iostat, iomsg)) then
               iomsg = 'set title: '//iomsg
               return
            endif
         case ('boxed')
            ! on the background when text box style 0 is drawn (gnuplot's svg textbox)
            boxed = self%textbox_drawn(0)
         case ('noboxed')
            boxed = .false.
         case default
            call fail('set title: unexpected "'//tokens(i)%text//'" (offset, font, left, center, right, tc, '// &
                      'noenhanced, boxed)', iostat, iomsg)
            return
         endselect
         i = i + 1_I4P
      enddo
      call self%figure%set_title(text, offset=offset)
      self%figure%panels(self%figure%current)%title_offset_system = systems
      self%figure%panels(self%figure%current)%title_boxed = boxed
      self%figure%panels(self%figure%current)%title_plain = plain
      self%figure%panels(self%figure%current)%title_anchor = anchor
      self%figure%panels(self%figure%current)%title_color = color
      endsubroutine title_option

      subroutine nonlinear_option
      !< gnuplot `set nonlinear x|y via EXPR inverse EXPR`: the axis placed linearly in the values of the first map (of
      !< `x`, of `y`), the second its inverse; see foresight_axes' nonlinear_axis. `z` and `cb`: log_map.
      type(expression_object) :: fwd  !< Forward map.
      type(expression_object) :: inv  !< Inverse map.
      character(len=1)        :: axis !< x or y.
      integer(I4P)            :: k    !< Token counter.
      integer(I4P)            :: v    !< Token of `via`.
      integer(I4P)            :: w    !< Token of `inverse`.

      if (size(tokens) < 2) then
         call fail('set nonlinear: x or y expected', iostat, iomsg)
         return
      endif
      if (tokens(2)%text == 'cb' .or. tokens(2)%text == 'z') then
         call log_map(tokens)
         return
      endif
      if (.not. (tokens(2)%text == 'x' .or. tokens(2)%text == 'y')) then
         call fail('set nonlinear: x, y, z or cb expected (x2, y2 and r are not supported), found "'// &
                   tokens(2)%text//'"', iostat, iomsg)
         return
      endif
      axis = tokens(2)%text
      v = 0_I4P
      w = 0_I4P
      do k = 3_I4P, size(tokens, kind=I4P)
         if (tokens(k)%text == 'via') v = k
         if (keyword(tokens(k)%text, 'inverse', 3_I4P)) w = k
      enddo
      if (v /= 3_I4P .or. w <= v + 1_I4P .or. w >= size(tokens, kind=I4P)) then
         call fail('set nonlinear: via EXPR inverse EXPR expected', iostat, iomsg)
         return
      endif
      associate(panel => self%figure%panels(self%figure%current))
         call fwd%compile(expression_source(tokens(v + 1_I4P:w - 1_I4P)), iostat, iomsg, variable=axis, &
                          degrees=panel%degrees, symbols=self%symbols)
         if (iostat /= 0_I4P) then
            iomsg = 'set nonlinear: via: '//iomsg
            return
         endif
         call inv%compile(expression_source(tokens(w + 1_I4P:)), iostat, iomsg, variable=axis, &
                          degrees=panel%degrees, symbols=self%symbols)
         if (iostat /= 0_I4P) then
            iomsg = 'set nonlinear: inverse: '//iomsg
            return
         endif
         call grow_maps
         if (axis == 'x') then
            panel%link_maps(5) = fwd
            panel%link_maps(6) = inv
            panel%nonlinear_x = .true.
         else
            panel%link_maps(7) = fwd
            panel%link_maps(8) = inv
            panel%nonlinear_y = .true.
         endif
      endassociate
      endsubroutine nonlinear_option

      subroutine log_map(toks)
      !< `set nonlinear z|cb via EXPR inverse EXPR` (the variable z): a base 10 logarithm and its inverse (gnuplot's
      !< `via log10(z) inverse 10**z`), the axis logarithmic as `set logscale`; other maps not supported.
      type(token_object), intent(in) :: toks(:) !< Command tokens.
      type(expression_object)        :: fwd     !< Forward map.
      type(expression_object)        :: inv     !< Inverse map.
      integer(I4P)                   :: k       !< Token counter.
      integer(I4P)                   :: v       !< Token of `via`.
      integer(I4P)                   :: w       !< Token of `inverse`.
      logical                        :: logs    !< The maps are log10 and its inverse.

      v = 0_I4P
      w = 0_I4P
      do k = 3_I4P, size(toks, kind=I4P)
         if (toks(k)%text == 'via') v = k
         if (keyword(toks(k)%text, 'inverse', 3_I4P)) w = k
      enddo
      if (v /= 3_I4P .or. w <= v + 1_I4P .or. w >= size(toks, kind=I4P)) then
         call fail('set nonlinear: via EXPR inverse EXPR expected', iostat, iomsg)
         return
      endif
      call fwd%compile(expression_source(toks(v + 1_I4P:w - 1_I4P)), iostat, iomsg, variable='z', &
                       symbols=self%symbols)
      if (iostat /= 0_I4P) then
         iomsg = 'set nonlinear: via: '//iomsg
         return
      endif
      call inv%compile(expression_source(toks(w + 1_I4P:)), iostat, iomsg, variable='z', symbols=self%symbols)
      if (iostat /= 0_I4P) then
         iomsg = 'set nonlinear: inverse: '//iomsg
         return
      endif
      logs = near(fwd%value_at(10.0_R8P, host=self), 1.0_R8P) .and. near(fwd%value_at(1000.0_R8P, host=self), 3.0_R8P) .and. &
             near(fwd%value_at(0.01_R8P, host=self), -2.0_R8P) .and. near(inv%value_at(2.0_R8P, host=self), 100.0_R8P) .and. &
             near(inv%value_at(-1.0_R8P, host=self), 0.1_R8P)
      if (.not. logs) then
         call fail('set nonlinear '//toks(2)%text//': only a base 10 logarithm (via log10(z) inverse 10**z) is '// &
                   'supported', iostat, iomsg)
         return
      endif
      if (toks(2)%text == 'z') then
         self%figure%panels(self%figure%current)%zaxis%log = .true.
      else
         call self%figure%set_logscale('cb')
      endif
      endsubroutine log_map

      pure function near(a, b) result(yes)
      !< Whether `a` is finite and within 1e-7 (relative to `b`, at least 1) of `b` (no comparison of a NaN: the debug
      !< builds trap it).
      real(R8P), intent(in) :: a   !< Value.
      real(R8P), intent(in) :: b   !< Expected value.
      logical               :: yes !< Near.

      yes = .false.
      if (ieee_is_finite(a)) yes = abs(a - b) < 1.0e-7_R8P * max(1.0_R8P, abs(b))
      endfunction near

      subroutine grow_maps
      !< The maps of the current panel, 8 (link and nonlinear), those set kept.
      type(expression_object), allocatable :: maps(:) !< Maps.
      integer(I4P)                         :: k       !< Counter.

      associate(panel => self%figure%panels(self%figure%current))
         if (allocated(panel%link_maps)) then
            if (size(panel%link_maps) >= 8) return
            allocate(maps(8))
            do k = 1_I4P, size(panel%link_maps, kind=I4P)
               maps(k) = panel%link_maps(k)
            enddo
            call move_alloc(maps, panel%link_maps)
         else
            allocate(panel%link_maps(8))
         endif
      endassociate
      endsubroutine grow_maps

      subroutine link_option
      !< gnuplot `set link x2|y2 [via EXPR inverse EXPR]` (`x`, `y` name them too): the secondary axis on the range of
      !< the first, its ticks through the maps (of `x`, of `y`), its data plotted through the inverse.
      type(expression_object)       :: fwd     !< Forward map.
      type(expression_object)       :: inv     !< Inverse map.
      character(len=:), allocatable :: axis    !< x2 or y2.
      character(len=1)              :: dummy   !< Map variable.
      integer(I4P)                  :: k       !< Token counter.
      integer(I4P)                  :: v       !< Token of `via`.
      integer(I4P)                  :: w       !< Token of `inverse`.

      if (size(tokens) < 2) then
         call fail('set link: x2 or y2 expected', iostat, iomsg)
         return
      endif
      axis = tokens(2)%text
      if (axis == 'x') axis = 'x2'
      if (axis == 'y') axis = 'y2'
      if (.not. (axis == 'x2' .or. axis == 'y2')) then
         call fail('set link: x2 or y2 expected, found "'//tokens(2)%text//'"', iostat, iomsg)
         return
      endif
      dummy = axis(1:1)
      v = 0_I4P
      w = 0_I4P
      do k = 3_I4P, size(tokens, kind=I4P)
         if (tokens(k)%text == 'via') v = k
         if (keyword(tokens(k)%text, 'inverse', 3_I4P)) w = k
      enddo
      associate(panel => self%figure%panels(self%figure%current))
         if (v == 0_I4P) then
            if (size(tokens) > 2) then
               call fail('set link: via EXPR inverse EXPR expected', iostat, iomsg)
               return
            endif
            if (axis == 'x2') then
               panel%link_x2 = .true.
               panel%link_x2_via = .false.
            else
               panel%link_y2 = .true.
               panel%link_y2_via = .false.
            endif
            return
         endif
         if (v /= 3_I4P .or. w <= v + 1_I4P .or. w >= size(tokens, kind=I4P)) then
            call fail('set link: via EXPR inverse EXPR expected', iostat, iomsg)
            return
         endif
         call fwd%compile(expression_source(tokens(v + 1_I4P:w - 1_I4P)), iostat, iomsg, variable=dummy, &
                          degrees=panel%degrees, symbols=self%symbols)
         if (iostat /= 0_I4P) then
            iomsg = 'set link: via: '//iomsg
            return
         endif
         call inv%compile(expression_source(tokens(w + 1_I4P:)), iostat, iomsg, variable=dummy, &
                          degrees=panel%degrees, symbols=self%symbols)
         if (iostat /= 0_I4P) then
            iomsg = 'set link: inverse: '//iomsg
            return
         endif
         call grow_maps
         if (axis == 'x2') then
            panel%link_maps(1) = fwd
            panel%link_maps(2) = inv
            panel%link_x2 = .true.
            panel%link_x2_via = .true.
         else
            panel%link_maps(3) = fwd
            panel%link_maps(4) = inv
            panel%link_y2 = .true.
            panel%link_y2_via = .true.
         endif
      endassociate
      endsubroutine link_option

      subroutine pair_option(default, words)
      !< `set origin [X,Y]` and `set size [W,H]`, page fractions; no values restore `default`.
      real(R8P),          intent(in) :: default(:) !< Default values.
      type(token_object), intent(in) :: words(:)   !< Option tokens (of size, without the aspect words).
      type(token_object), allocatable :: tokens(:) !< Option tokens.
      real(R8P)                       :: pair(2)   !< Values.

      tokens = words
      pair = default
      if (size(tokens) > 1) then
         if (size(tokens) /= 4 .or. tokens(2)%kind /= TOKEN_WORD .or. tokens(3)%kind /= TOKEN_COMMA .or. &
             tokens(4)%kind /= TOKEN_WORD) then
            call fail('set '//option//': two numbers X,Y expected', iostat, iomsg)
            return
         endif
         ! numbers or constant expressions (`set size dx,dy`, `set origin 0*dx,1*dy`)
         block
            integer(I4P) :: j !< Field.
            integer(I4P) :: q !< Token.

            do j = 1_I4P, 2_I4P
               q = 2_I4P * j - 1_I4P
               if (.not. next_real(tokens, q, pair(j), iostat, iomsg, self%symbols, host=self)) then
                  call fail('set '//option//': two numbers X,Y expected', iostat, iomsg)
                  return
               endif
            enddo
         endblock
      endif
      if (keyword(option, 'size', 2_I4P)) then
         if (any(pair <= 0.0_R8P)) then
            call fail('set size: the size must be positive', iostat, iomsg)
            return
         endif
         call self%figure%set_size(pair(1), pair(2))
      else
         call self%figure%set_origin(pair(1), pair(2))
      endif
      endsubroutine pair_option

      subroutine paxis_option
      !< `set paxis N range [min:max]|tics [auto|STEP|START,STEP[,END]]|label "text"`.
      real(R8P)    :: v    !< Axis number.
      integer(I4P) :: n    !< Axis number.

      if (size(tokens) < 3) then
         call fail('set paxis: N range|tics|label expected', iostat, iomsg)
         return
      endif
      if (.not. to_number(tokens(2)%text, v)) then
         ! a constant expression: `set for [i=1:5] paxis i tics`
         block
            character(len=:), allocatable :: message !< Not a constant.
            integer(I4P)                  :: status  !< Constant status.

            call self%symbols%constant(trim(tokens(2)%text), v, status, message, host=self)
            if (status /= 0_I4P) then
               call fail('set paxis: an axis number is expected, found "'//tokens(2)%text//'"', iostat, iomsg)
               return
            endif
         endblock
      endif
      if (v < 1.0_R8P .or. v > 1000.0_R8P .or. v /= aint(v)) then
         call fail('set paxis: the axis number is 1 to 1000', iostat, iomsg)
         return
      endif
      n = int(v, I4P)
      ! the axis exists before its settings change in place
      call self%figure%set_paxis(n)
      associate(panel => self%figure%panels(self%figure%current))
         if (keyword(tokens(3)%text, 'range', 3_I4P)) then
            if (size(tokens) < 4) then
               call fail('set paxis: range [min:max] expected', iostat, iomsg)
               return
            endif
            ! the range options after it, as set xrange's: reverse (an axis with an autoscaled end), extend
            block
               integer(I4P) :: k !< Option counter.

               do k = 5_I4P, size(tokens, kind=I4P)
                  select case (tokens(k)%text)
                  case ('reverse', 'noreverse')
                     panel%paxes(n)%axis%reverse = tokens(k)%text == 'reverse'
                  case ('extend', 'noextend')
                     panel%paxes(n)%axis%noextend = tokens(k)%text == 'noextend'
                  case ('writeback', 'nowriteback', 'restore')
                     continue
                  case default
                     call fail('set paxis: range [min:max] [reverse|noreverse] [extend|noextend] expected, found "'// &
                               tokens(k)%text//'"', iostat, iomsg)
                     return
                  endselect
               enddo
            endblock
            block
               integer(I4P) :: colon !< Separator position.

               colon = index(tokens(4)%text, ':', kind=I4P)
               if (tokens(4)%kind /= TOKEN_RANGE .or. colon == 0_I4P) then
                  call fail('set paxis: range [min:max] expected', iostat, iomsg)
                  return
               endif
               associate(axis => panel%paxes(n)%axis)
                  call range_end(tokens(4)%text(1:colon - 1_I4P), axis%min_fixed, axis%min_user, 1_I4P)
                  if (iostat /= 0_I4P) return
                  call range_end(tokens(4)%text(colon + 1_I4P:), axis%max_fixed, axis%max_user, 2_I4P)
               endassociate
            endblock
         elseif (keyword(tokens(3)%text, 'tics', 3_I4P)) then
            call tics_option(panel%paxes(n)%axis%tics, tokens(3:))
         elseif (keyword(tokens(3)%text, 'label', 3_I4P)) then
            if (size(tokens) /= 4 .or. tokens(4)%kind /= TOKEN_STRING) then
               call fail('set paxis: label "text" expected', iostat, iomsg)
               return
            endif
            panel%paxes(n)%label = tokens(4)%text
         else
            call fail('set paxis: unsupported option "'//tokens(3)%text//'" (range, tics, label)', iostat, iomsg)
         endif
      endassociate
      endsubroutine paxis_option

      subroutine polar_grid_option
      !< gnuplot `set polar grid [T[, R]] [qnorm [Q]|gauss|cauchy|exp|box [kdensity]] [scale S] [theta [MIN:MAX]]
      !< [r [MIN:MAX]]`: the segments of the grid of `with surface` (T in 6..999, R in 2..100, others ignored), the
      !< weighting of the data and the clipping of the grid; a theta end below 0 a turn later.
      integer(I4P)                  :: k     !< Token.
      integer(I4P)                  :: n     !< Number read.
      real(R8P)                     :: v     !< Value read.
      real(R8P)                     :: lim(2) !< Range limits.
      character(len=:), allocatable :: part  !< A range limit as written.

      k = 3_I4P
      associate(grid => self%polar_grid)
         if (k <= size(tokens, kind=I4P)) then
            if (verify(tokens(k)%text(1:1), '0123456789') == 0) then
               ! next_integer reads the token after its index
               k = k - 1_I4P
               if (.not. next_integer(tokens, k, n, iostat, iomsg, self%symbols, host=self)) return
               if (n > 5_I4P .and. n < 1000_I4P) grid%theta_segments = n
               if (k < size(tokens, kind=I4P)) then
                  if (tokens(k + 1_I4P)%kind == TOKEN_COMMA) then
                     k = k + 1_I4P
                     if (.not. next_integer(tokens, k, n, iostat, iomsg, self%symbols, host=self)) return
                     if (n > 1_I4P .and. n < 101_I4P) grid%r_segments = n
                  endif
               endif
               k = k + 1_I4P
            endif
         endif
         do while (k <= size(tokens, kind=I4P))
            select case (tokens(k)%text)
            case ('qnorm', 'gauss', 'cauchy', 'exp', 'box')
               grid%mode = index('qgceb', tokens(k)%text(1:1), kind=I4P)
               if (tokens(k)%text == 'qnorm' .and. k < size(tokens, kind=I4P)) then
                  if (verify(tokens(k + 1_I4P)%text(1:1), '0123456789') == 0) then
                     if (.not. next_integer(tokens, k, n, iostat, iomsg, self%symbols, host=self)) return
                     if (n > 0_I4P .and. n < 25_I4P) grid%norm_q = n
                  endif
               endif
               grid%kdensity = .false.
               if (k < size(tokens, kind=I4P)) then
                  if (tokens(k + 1_I4P)%text == 'kdensity') then
                     grid%kdensity = .true.
                     k = k + 1_I4P
                  endif
               endif
            case ('scale')
               if (.not. next_real(tokens, k, v, iostat, iomsg, self%symbols, host=self)) return
               grid%scale = v
               if (.not. grid%scale > 0.0_R8P) grid%scale = 1.0_R8P
            case ('theta', 'r')
               if (k == size(tokens, kind=I4P)) then
                  call fail('set polar grid: '//tokens(k)%text//' [min:max] expected', iostat, iomsg)
                  return
               endif
               if (tokens(k + 1_I4P)%kind /= TOKEN_RANGE .or. index(tokens(k + 1_I4P)%text, ':') == 0) then
                  call fail('set polar grid: '//tokens(k)%text//' [min:max] expected', iostat, iomsg)
                  return
               endif
               lim = merge([0.0_R8P, 360.0_R8P], [0.0_R8P, huge(1.0_R8P)], tokens(k)%text == 'theta')
               do n = 1_I4P, 2_I4P
                  if (n == 1_I4P) then
                     part = trim(adjustl(tokens(k + 1_I4P)%text(1:index(tokens(k + 1_I4P)%text, ':') - 1)))
                  else
                     part = trim(adjustl(tokens(k + 1_I4P)%text(index(tokens(k + 1_I4P)%text, ':') + 1:)))
                  endif
                  if (len(part) == 0 .or. part == '*') cycle
                  call self%symbols%constant(part, v, iostat, iomsg, degrees=self%figure%panels(self%figure%current)%degrees, &
                        host=self)
                  if (iostat /= 0_I4P) then
                     iomsg = 'set polar grid: '//iomsg
                     return
                  endif
                  lim(n) = v
               enddo
               if (tokens(k)%text == 'theta') then
                  if (lim(2) < 0.0_R8P) lim(2) = lim(2) + 360.0_R8P
                  grid%tmin = lim(1)
                  grid%tmax = lim(2)
               else
                  grid%rmin = lim(1)
                  grid%rmax = lim(2)
               endif
               k = k + 1_I4P
            case default
               call fail('set polar grid: unexpected "'//tokens(k)%text//'" (T,R, qnorm, gauss, cauchy, exp, box, '// &
                         'kdensity, scale, theta [min:max], r [min:max])', iostat, iomsg)
               return
            endselect
            k = k + 1_I4P
         enddo
      endassociate
      endsubroutine polar_grid_option

      subroutine size_option
      !< `set size [square|nosquare|ratio R|noratio] [W,H]`: the plot area aspect, and the page fractions of the plot
      !< (no values restore 1,1).
      type(token_object), allocatable :: rest(:) !< Size tokens, aspect words removed.
      real(R8P)                       :: ratio   !< Height over width.
      logical                         :: aspect  !< An aspect word given.

      allocate(rest(1))
      rest(1) = tokens(1)
      aspect = .false.
      ratio = 0.0_R8P
      i = 2_I4P
      do while (i <= size(tokens, kind=I4P))
         if (tokens(i)%kind == TOKEN_WORD .and. keyword(tokens(i)%text, 'square', 2_I4P)) then
            aspect = .true.
            ratio = 1.0_R8P
         elseif (tokens(i)%kind == TOKEN_WORD .and. (keyword(tokens(i)%text, 'nosquare', 4_I4P) .or. &
                                                     keyword(tokens(i)%text, 'noratio', 4_I4P))) then
            aspect = .true.
            ratio = 0.0_R8P
         elseif (tokens(i)%kind == TOKEN_WORD .and. keyword(tokens(i)%text, 'ratio', 2_I4P)) then
            aspect = .true.
            i = i + 1_I4P
            ok_ratio: block
               if (i <= size(tokens, kind=I4P)) then
                  if (to_number(tokens(i)%text, ratio)) exit ok_ratio
               endif
               call fail('set size: ratio needs a number', iostat, iomsg)
               return
            endblock ok_ratio
         else
            call push(rest, tokens(i))
         endif
         i = i + 1_I4P
      enddo
      if (aspect) call self%figure%set_size(ratio=ratio)
      if (aspect .and. size(rest) == 1) return
      call pair_option([1.0_R8P, 1.0_R8P], rest)
      endsubroutine size_option

      subroutine grid_option
      !< `set grid [[no]{m}{x|y|x2|y2}tics|x|y|x2|y2|mx|my]... [front|back|layerdefault] [lt N] [lc C] [lw W] [dt N]
      !< [polar [STEP]] [spiderplot]`, as gnuplot: the named lines turned on (off with no), the others kept, x and y when
      !< none is; the line style of the grid; the polar grid with spokes every STEP (30 by default) in the angle unit.
      real(R8P)                     :: step   !< Spoke step.
      real(R8P)                     :: v      !< A number.
      logical                       :: lines(6) !< x, y, x2, y2, mx, my.
      logical                       :: polar  !< polar given.
      logical                       :: rings  !< r given: the rings at the r ticks.
      logical                       :: tokens_black !< `lt black` read.
      logical                       :: no_rings !< nor given.
      character(len=:), allocatable :: w      !< Word.
      character(len=:), allocatable :: base   !< Word without no.
      type(line_style_object)       :: style  !< Line properties.
      integer(I4P)                  :: k      !< Line index.
      logical                       :: z_named !< The z grid named.

      associate(panel => self%figure%panels(self%figure%current))
         lines = panel%grid_lines
      endassociate
      z_named = .false.
      polar = .false.
      tokens_black = .false.
      rings = .false.
      no_rings = .false.
      step = 30.0_R8P
      i = 2_I4P
      do while (i <= size(tokens, kind=I4P))
         w = tokens(i)%text
         base = w
         if (len(w) > 2) then
            if (w(1:2) == 'no') base = w(3:)
         endif
         k = grid_line_index(base)
         if (k > 0_I4P) then
            lines(k) = base == w
         elseif (is_word(base, 'z ztics')) then
            ! the z grid of the 3D views, at the z ticks on the back walls
            self%figure%panels(self%figure%current)%view3d%grid_z = base == w
            z_named = .true.
         elseif (is_word(base, 'mz mztics')) then
            ! at the minor z ticks
            self%figure%panels(self%figure%current)%view3d%grid_mz = base == w
            z_named = .true.
         elseif (is_word(base, 'cb cbtics mcb mcbtics')) then
            ! lines across the color box at its (minor) ticks
            self%figure%panels(self%figure%current)%grid_cb(merge(2_I4P, 1_I4P, base(1:1) == 'm')) = base == w
         elseif (keyword(base, 'vertical', 4_I4P)) then
            ! the vertical grid lines of the 3D views, at the x and y ticks on the back walls
            self%figure%panels(self%figure%current)%view3d%grid_vertical = base == w
         elseif (is_word(w, 'front back layerdefault')) then
            call self%figure%set_grid(front=w == 'front')
         elseif (keyword(w, 'spiderplot', 6_I4P)) then
            call self%figure%set_grid(spider=.true.)
         elseif (is_word(w, 'r rtics')) then
            ! gnuplot's polar grid at the r ticks: the rings (with polar, its spokes too)
            rings = .true.
         elseif (is_word(w, 'nor nortics')) then
            rings = .false.
            no_rings = .true.
         elseif (keyword(w, 'polar', 2_I4P)) then
            polar = .true.
            if (i < size(tokens, kind=I4P)) then
               if (to_number(tokens(i + 1_I4P)%text, v)) then
                  step = v
                  ! in the angle unit, but beyond a full turn of radians in degrees, as gnuplot's (`polar 60`)
                  if (.not. self%figure%panels(self%figure%current)%degrees .and. v <= 2.0_R8P * acos(-1.0_R8P)) &
                     step = step * (180.0_R8P / acos(-1.0_R8P))
                  i = i + 1_I4P
               endif
            endif
            if (.not. (step > 0.0_R8P .and. step < 360.0_R8P)) then
               call fail('set grid polar: the step must be positive and below a full turn', iostat, iomsg)
               return
            endif
         elseif (is_line_option(w)) then
            if (keyword(w, 'linetype', 5_I4P) .or. w == 'lt') then
               ! lt 0: gnuplot's grid dots, lt -1 (black): the border's solid black
               if (i < size(tokens, kind=I4P)) then
                  if (tokens(i + 1_I4P)%text == 'black') then
                     tokens_black = .true.
                  endif
               endif
               if (tokens_black) then
                  i = i + 1_I4P
                  v = -1.0_R8P
                  tokens_black = .false.
               elseif (.not. next_real(tokens, i, v, iostat, iomsg, self%symbols, host=self)) then
                  return
               endif
               if (nint(v) == 0) then
                  call self%figure%set_grid(lc='', dt=0_I4P)
               elseif (nint(v) == -1) then
                  call self%figure%set_grid(lc='black', dt=1_I4P)
               else
                  call self%figure%set_grid(lc=default_color(int(v, I4P), &
                                            self%figure%panels(self%figure%current)%linecolors), dt=1_I4P)
               endif
            else
               if (.not. line_option(tokens, i, style, iostat, iomsg, &
                                     self%figure%panels(self%figure%current)%linecolors, self%symbols, host=self, &
                                           dash_patterns=self%figure%dashes)) return
               if (allocated(style%lc)) call self%figure%set_grid(lc=style%lc)
               if (keyword(w, 'linewidth', 5_I4P) .or. w == 'lw') call self%figure%set_grid(lw=style%lw)
               if (keyword(w, 'dashtype', 5_I4P) .or. w == 'dt') call self%figure%set_grid(dt=style%dt)
            endif
         elseif (tokens(i)%kind == TOKEN_COMMA) then
            ! the minor grid's style follows: the same here
            continue
         else
            call fail('set grid: unsupported option "'//w//'" (x, y, z, x2, y2, mx, my, mz and their {no}{m}tics '// &
                      'forms, vertical, r, front, back, layerdefault, lt, lc, lw, dt, polar [STEP], spiderplot)', &
                      iostat, iomsg)
            return
         endif
         i = i + 1_I4P
      enddo
      if (.not. any(lines) .and. .not. z_named) lines(1:2) = .true.
      if (polar) then
         call self%figure%set_grid(.true., polar=step, lines=lines)
      elseif (rings) then
         ! the rings alone: no spoke (a step of a full turn draws none)
         call self%figure%set_grid(.true., polar=360.0_R8P, lines=lines)
      elseif (no_rings) then
         call self%figure%set_grid(polar=0.0_R8P)
      else
         call self%figure%set_grid(.true., lines=lines)
         if (size(tokens) == 1 .or. any(is_word_list(tokens(2:)))) then
            call self%figure%set_grid(polar=0.0_R8P)
         endif
      endif
      endsubroutine grid_option

      pure function grid_line_index(w) result(k)
      !< Index of a grid line word: x, y, x2, y2, mx, my or their tics forms (xtics, mxtics, ...); 0 if none.
      character(len=*), intent(in) :: w !< Word.
      integer(I4P)                 :: k !< x, y, x2, y2, mx, my: 1 to 6.

      select case (w)
      case ('x', 'xtics', 'xtic')
         k = 1_I4P
      case ('y', 'ytics', 'ytic')
         k = 2_I4P
      case ('x2', 'x2tics', 'x2tic')
         k = 3_I4P
      case ('y2', 'y2tics', 'y2tic')
         k = 4_I4P
      case ('mx', 'mxtics', 'mxtic')
         k = 5_I4P
      case ('my', 'mytics', 'mytic')
         k = 6_I4P
      case default
         k = 0_I4P
      endselect
      endfunction grid_line_index

      pure function is_word_list(toks) result(yes)
      !< Per token: whether it names a grid line (a rectangular grid asked).
      type(token_object), intent(in) :: toks(:) !< Tokens.
      logical                        :: yes(size(toks)) !< Grid line words.
      integer(I4P)                   :: k       !< Counter.

      do k = 1_I4P, size(toks, kind=I4P)
         yes(k) = grid_line_index(toks(k)%text) > 0_I4P
      enddo
      endfunction is_word_list

      subroutine theta_option
      !< `set theta [right|top|left|bottom] [clockwise|cw|counterclockwise|ccw]`; no words restore right ccw.
      character(len=6) :: origin    !< Direction of theta = 0.
      logical          :: clockwise !< Theta grows clockwise.

      origin = 'right'
      clockwise = .false.
      do i = 2_I4P, size(tokens, kind=I4P)
         if (keyword(tokens(i)%text, 'right', 1_I4P)) then
            origin = 'right'
         elseif (keyword(tokens(i)%text, 'top', 1_I4P)) then
            origin = 'top'
         elseif (keyword(tokens(i)%text, 'left', 1_I4P)) then
            origin = 'left'
         elseif (keyword(tokens(i)%text, 'bottom', 1_I4P)) then
            origin = 'bottom'
         elseif (tokens(i)%text == 'clockwise' .or. tokens(i)%text == 'cw') then
            clockwise = .true.
         elseif (tokens(i)%text == 'counterclockwise' .or. tokens(i)%text == 'ccw') then
            clockwise = .false.
         else
            call fail('set theta: unsupported option "'//tokens(i)%text//'" (right, top, left, bottom, clockwise, '// &
                      'counterclockwise)', iostat, iomsg)
            return
         endif
      enddo
      call self%figure%set_theta(trim(origin), clockwise)
      endsubroutine theta_option

      subroutine ttics_option
      !< `set ttics [[START,]STEP] [format FMT] [font F] [rotate|norotate] [offset R]`: theta labels [deg]; no step:
      !< every 45 degrees; FMT a string expression; the font read and ignored; `rotate` turns the labels along their
      !< angle, `offset` moves them out (gnuplot's radial use of its x), alone they keep the ticks.
      character(len=:), allocatable :: format  !< Label format.
      character(len=:), allocatable :: message !< Format problem.
      real(R8P)                     :: v(2)    !< Start, step.
      integer(I4P)                  :: n       !< Position tokens.
      integer(I4P)                  :: last    !< Last token before `font`.
      integer(I4P)                  :: j       !< Format expression end.
      integer(I4P)                  :: k       !< Token counter.
      type(token_object), allocatable :: kept(:) !< The tokens but the label options.
      logical                       :: rotated !< `rotate` or `norotate` given.
      logical                       :: shifted !< `offset` given.
      real(R8P)                     :: shift   !< Radial offset.
      logical                       :: turn    !< `rotate`.

      ! `rotate [by A]`, `norotate`, `offset X[,Y]`: taken out of the tokens
      rotated = .false.
      shifted = .false.
      turn = .false.
      shift = 0.0_R8P
      allocate(kept(0))
      k = 1_I4P
      do while (k <= size(tokens, kind=I4P))
         if (tokens(k)%kind == TOKEN_WORD .and. (tokens(k)%text == 'rotate' .or. tokens(k)%text == 'norotate')) then
            rotated = .true.
            turn = tokens(k)%text == 'rotate'
            if (turn .and. k + 1_I4P < size(tokens, kind=I4P)) then
               if (tokens(k + 1_I4P)%text == 'by') k = k + 2_I4P
            endif
         elseif (tokens(k)%kind == TOKEN_WORD .and. tokens(k)%text == 'offset') then
            if (k == size(tokens, kind=I4P)) then
               call fail('set ttics: offset R expected', iostat, iomsg)
               return
            endif
            k = k + 1_I4P
            if (.not. to_number(tokens(k)%text, shift)) then
               call fail('set ttics: offset R expected (a number, the radial shift)', iostat, iomsg)
               return
            endif
            shifted = .true.
            ! a y offset read and ignored, as gnuplot
            if (k + 2_I4P <= size(tokens, kind=I4P)) then
               if (tokens(k + 1_I4P)%kind == TOKEN_COMMA) k = k + 2_I4P
            endif
         else
            call push(kept, tokens(k))
         endif
         k = k + 1_I4P
      enddo
      associate(ttics => self%figure%panels(self%figure%current)%ttics)
         if (rotated) ttics%rotate = merge(90.0_R8P, 0.0_R8P, turn)
         if (shifted) ttics%offset(1) = shift
         ! the label options alone: the ticks kept (on if off)
         if ((rotated .or. shifted) .and. size(kept) == 1) then
            if (ttics%mode == TICS_NONE) call self%figure%set_ttics()
            return
         endif
      endassociate
      call ttics_positions(kept)
      endsubroutine ttics_option

      subroutine ttics_positions(tokens)
      !< The positions, list and format of `set ttics` (see `ttics_option`), its label options taken out.
      type(token_object), intent(in) :: tokens(:) !< Option tokens.
      character(len=:), allocatable :: format  !< Label format.
      character(len=:), allocatable :: message !< Format problem.
      real(R8P)                     :: v(3)    !< Start, step, end.
      integer(I4P)                  :: n       !< Position tokens.
      integer(I4P)                  :: last    !< Last token before `font`.
      integer(I4P)                  :: j       !< Format expression end.
      integer(I4P)                  :: k       !< Token counter.
      real(R8P)                     :: turned  !< Label rotation kept.
      real(R8P)                     :: moved   !< Label offset kept.

      associate(ttics => self%figure%panels(self%figure%current)%ttics)
         turned = ttics%rotate
         moved = ttics%offset(1)
      endassociate
      last = size(tokens, kind=I4P)
      ! `[add] ("label" angle [level], ...)`: an explicit list, replacing the labels or added to them
      if (last >= 2_I4P) then
         block
            type(tic_item), allocatable :: items(:) !< List items.
            logical                     :: add      !< `add`.
            integer(I4P)                :: at       !< List token.

            add = tokens(2)%text == 'add'
            at = merge(3_I4P, 2_I4P, add)
            if (at <= last) then
               if (tokens(at)%text(1:min(1, len(tokens(at)%text))) == '(') then
                  ! `font F` after the list: the labels' font, as the other tics options
                  if (at + 2_I4P == last) then
                     if (tokens(at + 1_I4P)%text == 'font') then
                        j = at + 1_I4P
                        if (.not. font_spec(self, tokens, j, self%figure%panels(self%figure%current)%ttics%font, &
                                            iostat, iomsg)) then
                           iomsg = 'set ttics: '//iomsg
                           return
                        endif
                        last = at
                     endif
                  endif
                  if (at /= last) then
                     call fail('set ttics: unexpected "'//tokens(at + 1_I4P)%text//'" after the list', iostat, iomsg)
                     return
                  endif
                  call list_items(tokens(at)%text, items)
                  if (iostat /= 0_I4P) return
                  associate(ttics => self%figure%panels(self%figure%current)%ttics)
                     if (ttics%mode == TICS_NONE) call self%figure%set_ttics()
                     call ttics%set_list(items, add)
                  endassociate
                  return
               endif
            endif
         endblock
      endif
      ! `font F` at the end: the labels' font
      if (last >= 3_I4P) then
         if (tokens(last - 1_I4P)%kind == TOKEN_WORD .and. tokens(last - 1_I4P)%text == 'font') then
            j = last - 1_I4P
            if (.not. font_spec(self, tokens, j, self%figure%panels(self%figure%current)%ttics%font, iostat, &
                                iomsg)) then
               iomsg = 'set ttics: '//iomsg
               return
            endif
            last = last - 2_I4P
         endif
      endif
      ! `format EXPRESSION`, a string expression (`"%g".GPVAL_DEGREE_SIGN`)
      n = last - 1_I4P
      do k = 2_I4P, last - 1_I4P
         if (tokens(k)%kind == TOKEN_WORD .and. keyword(tokens(k)%text, 'format', 1_I4P)) then
            j = k + 1_I4P
            if (.not. string_expression(self, tokens(1:last), j, format, iostat, iomsg)) then
               iomsg = 'set ttics: format: '//iomsg
               return
            endif
            if (j /= last) then
               call fail('set ttics: unexpected "'//tokens(j + 1_I4P)%text//'" after the format', iostat, iomsg)
               return
            endif
            message = format_check(format)
            if (len(message) > 0) then
               call fail('set ttics: '//message, iostat, iomsg)
               return
            endif
            n = k - 2_I4P
            exit
         endif
      enddo
      select case (n)
      case (0_I4P)
         call self%figure%set_ttics(format=format)
      case (1_I4P)
         if (.not. to_number(tokens(2)%text, v(2))) n = -1_I4P
         if (n > 0_I4P) then
            if (.not. v(2) > 0.0_R8P) n = -1_I4P
         endif
         if (n > 0_I4P) call self%figure%set_ttics(step=v(2), format=format)
      case (3_I4P)
         if (tokens(3)%kind /= TOKEN_COMMA .or. .not. to_number(tokens(2)%text, v(1)) .or. &
             .not. to_number(tokens(4)%text, v(2))) n = -1_I4P
         if (n > 0_I4P) then
            if (.not. v(2) > 0.0_R8P) n = -1_I4P
         endif
         if (n > 0_I4P) call self%figure%set_ttics(step=v(2), start=v(1), format=format)
      case (5_I4P)
         ! START,STEP,END: the labels up to END
         if (tokens(3)%kind /= TOKEN_COMMA .or. tokens(5)%kind /= TOKEN_COMMA .or. &
             .not. to_number(tokens(2)%text, v(1)) .or. .not. to_number(tokens(4)%text, v(2)) .or. &
             .not. to_number(tokens(6)%text, v(3))) n = -1_I4P
         if (n > 0_I4P) then
            if (.not. v(2) > 0.0_R8P) n = -1_I4P
         endif
         if (n > 0_I4P) then
            call self%figure%set_ttics(step=v(2), start=v(1), format=format)
            call self%figure%panels(self%figure%current)%ttics%set_fixed(tokens(4)%text, tokens(2)%text, &
                                                                         tokens(6)%text, message)
            if (len(message) > 0) n = -1_I4P
         endif
      case default
         n = -1_I4P
      endselect
      if (n < 0_I4P) call fail('set ttics: supported forms are STEP, START,STEP and START,STEP,END (degrees, step > '// &
                               '0), with format "fmt"', iostat, iomsg)
      ! the label options survive the new positions
      associate(ttics => self%figure%panels(self%figure%current)%ttics)
         ttics%rotate = turned
         ttics%offset(1) = moved
      endassociate
      endsubroutine ttics_positions

      subroutine border_option
      !< `set border [MASK] [polar] [front|back|behind] [LINE OPTIONS]`: the sides of the frame (1 bottom, 2 left, 4 top,
      !< 8 right; 31 by default; MASK a number or a constant expression) and the circle of the largest r on a polar panel;
      !< the layer is read and ignored (the border over the data).
      integer(I4P) :: mask  !< Sides, -1 if not given.
      logical      :: polar !< Polar border.
      real(R8P)    :: v     !< Mask value.

      mask = -1_I4P
      polar = .false.
      i = 1_I4P
      do while (i < size(tokens, kind=I4P))
         i = i + 1_I4P
         if (tokens(i)%kind == TOKEN_WORD .and. keyword(tokens(i)%text, 'polar', 2_I4P)) then
            polar = .true.
         elseif (tokens(i)%kind == TOKEN_WORD .and. is_word(tokens(i)%text, 'front back behind')) then
            ! foresight draws the border over the data, gnuplot's default: the layer is read and ignored
            continue
         elseif (tokens(i)%kind == TOKEN_WORD .and. is_line_option(tokens(i)%text)) then
            if (.not. line_props(tokens, i, 'border')) return
         else
            ! the mask: a number or a constant expression (`set border bb`, `set border 31 + 768 + 96`)
            if (.not. to_number(tokens(i)%text, v) .or. expression_end(tokens, i) > i) then
               block
                  character(len=:), allocatable :: message !< Not a constant.
                  integer(I4P)                  :: status  !< Constant status.
                  integer(I4P)                  :: last    !< Last token of the expression.

                  last = expression_end(tokens, i)
                  call self%symbols%constant(expression_source(tokens(i:last)), v, status, message, host=self)
                  if (status /= 0_I4P) then
                     call fail('set border: unsupported option "'//tokens(i)%text//'" (MASK, polar, front, back, '// &
                               'behind, lt, lc, lw, dt)', iostat, iomsg)
                     return
                  endif
                  i = last
               endblock
            endif
            if (v < -4096.0_R8P .or. v > 4095.0_R8P .or. v /= aint(v)) then
               call fail('set border: the mask is an integer -4096 to 4095', iostat, iomsg)
               return
            endif
            ! a negative mask its bits, as gnuplot's integer (-1: every side of the 2D and 3D borders)
            mask = iand(int(v, I4P), 4095_I4P)
         endif
      enddo
      if (mask >= 0_I4P) then
         call self%figure%set_border(mask, polar)
      elseif (polar) then
         call self%figure%set_border(polar=.true.)
      else
         call self%figure%set_border()
      endif
      endsubroutine border_option

      function line_props(toks, k, what, axes) result(ok)
      !< A line property at token `k` (left on its last token) for the border or the zero axes: lt N (0 gnuplot's
      !< dots, -1 the frame's black solid, N the color of linetype N), lc, lw, dt.
      type(token_object), intent(in)           :: toks(:) !< Tokens.
      integer(I4P),       intent(inout)        :: k       !< Token counter.
      character(len=*),   intent(in)           :: what    !< `border` or `zeroaxis`.
      character(len=*),   intent(in), optional :: axes    !< Zero axes.
      logical                                  :: ok      !< Well formed.
      type(line_style_object)                  :: style   !< Line properties.
      real(R8P)                                :: v       !< A number.
      character(len=:), allocatable            :: w       !< Property.

      ok = .true.
      w = toks(k)%text
      if (keyword(w, 'linetype', 5_I4P) .or. w == 'lt') then
         ! lt black: gnuplot's -1
         v = -1.0_R8P
         if (k < size(toks, kind=I4P)) then
            if (toks(k + 1_I4P)%text == 'black') then
               k = k + 1_I4P
            else
               ok = next_real(toks, k, v, iostat, iomsg, self%symbols, host=self)
            endif
         else
            ok = next_real(toks, k, v, iostat, iomsg, self%symbols, host=self)
         endif
         if (.not. ok) return
         select case (nint(v))
         case (0)
            call apply_line(what, axes, lc='', dt=3_I4P)
         case (-1)
            call apply_line(what, axes, lc='', dt=1_I4P)
         case default
            call apply_line(what, axes, lc=default_color(int(v, I4P), self%figure%panels(self%figure%current)%linecolors), dt=1_I4P)
         endselect
         return
      endif
      ok = line_option(toks, k, style, iostat, iomsg, self%figure%panels(self%figure%current)%linecolors, self%symbols, host=self, &
            dash_patterns=self%figure%dashes)
      if (.not. ok) return
      if (keyword(w, 'linewidth', 5_I4P) .or. w == 'lw') then
         call apply_line(what, axes, lw=style%lw)
      elseif (keyword(w, 'dashtype', 5_I4P) .or. w == 'dt') then
         call apply_line(what, axes, dt=style%dt)
      elseif (allocated(style%lc)) then
         call apply_line(what, axes, lc=style%lc)
      else
         call fail('set '//what//': '//w//' does not apply', iostat, iomsg)
         ok = .false.
      endif
      endfunction line_props

      subroutine apply_line(what, axes, lc, lw, dt)
      !< Set a line property on the border (`what` border) or the zero axes `axes`.
      character(len=*), intent(in)           :: what !< `border` or `zeroaxis`.
      character(len=*), intent(in), optional :: axes !< Zero axes.
      character(len=*), intent(in), optional :: lc   !< Color.
      real(R8P),        intent(in), optional :: lw   !< Width.
      integer(I4P),     intent(in), optional :: dt   !< Dash type.

      if (what == 'border') then
         call self%figure%set_border_style(lc=lc, lw=lw, dt=dt)
      else
         call self%figure%set_zeroaxis(axes, lc=lc, lw=lw, dt=dt)
      endif
      endsubroutine apply_line

      subroutine zeroaxis_option(axes)
      !< gnuplot `set zeroaxis|xzeroaxis|yzeroaxis|x2zeroaxis|y2zeroaxis [lt N] [lc C] [lw W] [dt N]`: the lines at
      !< zero of `axes`, gnuplot's black dots by default.
      character(len=*), intent(in) :: axes !< Axes.

      call self%figure%set_zeroaxis(axes)
      i = 1_I4P
      do while (i < size(tokens, kind=I4P))
         i = i + 1_I4P
         if (tokens(i)%kind /= TOKEN_WORD .or. .not. is_line_option(tokens(i)%text)) then
            call fail('set '//option//': unsupported option "'//tokens(i)%text//'" (lt, lc, lw, dt)', iostat, iomsg)
            return
         endif
         if (.not. line_props(tokens, i, 'zeroaxis', axes)) return
      enddo
      endsubroutine zeroaxis_option

      subroutine autoscale_option
      !< gnuplot `set autoscale [AXES|AXESmin|AXESmax|AXESfix|fix|noextend|keepfix]...` (AXES x, y, x2, y2, cb, z, xy):
      !< the named axes (all without one) autoscaled again, `fix` and `noextend` their ends not extended to the ticks.
      logical :: named(6)  !< x, y, x2, y2, cb, z named.
      logical :: tight     !< fix or noextend.
      character(len=:), allocatable :: w !< Word.
      character(len=*), parameter   :: AXES(6) = [character(len=2) :: 'x', 'y', 'x2', 'y2', 'cb', 'z'] !< Axis names.
      integer(I4P) :: a    !< Axis counter.
      integer(I4P) :: k    !< Token counter.
      logical      :: ends(2) !< min, max autoscaled.

      named = .false.
      tight = .false.
      do k = 2_I4P, size(tokens, kind=I4P)
         w = tokens(k)%text
         ends = .true.
         if (w == 'fix' .or. w == 'noextend') then
            tight = .true.
            cycle
         endif
         if (w == 'keepfix') cycle
         if (w == 'xy') then
            named(1:2) = .true.
            call autoscale(1_I4P, ends, .false.)
            call autoscale(2_I4P, ends, .false.)
            cycle
         endif
         do a = 1_I4P, 6_I4P
            if (index(w, trim(AXES(a))) /= 1) cycle
            select case (w(len_trim(AXES(a)) + 1:))
            case ('')
               exit
            case ('min')
               ends = [.true., .false.]
               exit
            case ('max')
               ends = [.false., .true.]
               exit
            case ('fix', 'fixmin', 'fixmax')
               exit
            endselect
         enddo
         if (a > 6_I4P) then
            call fail('set autoscale: unsupported option "'//w//'" (x, y, x2, y2, cb, z, xy with min, max, fix; fix, '// &
                      'noextend)', iostat, iomsg)
            return
         endif
         named(a) = .true.
         call autoscale(a, ends, index(w, 'fix') > 0)
         ! `set autoscale x` (the axis name alone) forgets the limits of its ends, as gnuplot's set_autoscale_axis
         if (w == trim(AXES(a))) call forget_limits(a)
      enddo
      if (.not. any(named)) then
         do a = 1_I4P, 6_I4P
            call autoscale(a, [.true., .true.], tight)
         enddo
      elseif (tight) then
         do a = 1_I4P, 6_I4P
            if (named(a)) call autoscale(a, [.false., .false.], .true.)
         enddo
      endif
      endsubroutine autoscale_option

      subroutine forget_limits(a)
      !< The limits of the autoscaled ends of axis `a` (x, y, x2, y2, cb, z) forgotten.
      integer(I4P), intent(in) :: a !< Axis.

      associate(panel => self%figure%panels(self%figure%current))
         select case (a)
         case (1_I4P)
            panel%xaxis%bounded = .false.
         case (2_I4P)
            panel%yaxis%bounded = .false.
         case (3_I4P)
            panel%x2axis%bounded = .false.
         case (4_I4P)
            panel%y2axis%bounded = .false.
         case (6_I4P)
            panel%zaxis%bounded = .false.
         case default
            panel%cbaxis%bounded = .false.
         endselect
      endassociate
      endsubroutine forget_limits

      subroutine autoscale(a, ends, fix)
      !< Axis `a` (x, y, x2, y2, cb, z) autoscaled at its `ends` (min, max), not extended to the ticks with `fix`.
      integer(I4P), intent(in) :: a       !< Axis.
      logical,      intent(in) :: ends(:) !< min, max autoscaled.
      logical,      intent(in) :: fix     !< Ends at the data.

      associate(panel => self%figure%panels(self%figure%current))
         select case (a)
         case (1_I4P)
            call autoscale_axis(panel%xaxis, ends, fix)
         case (2_I4P)
            call autoscale_axis(panel%yaxis, ends, fix)
         case (3_I4P)
            call autoscale_axis(panel%x2axis, ends, fix)
         case (4_I4P)
            call autoscale_axis(panel%y2axis, ends, fix)
         case (6_I4P)
            call autoscale_axis(panel%zaxis, ends, fix)
         case default
            call autoscale_axis(panel%cbaxis, ends, fix)
         endselect
      endassociate
      endsubroutine autoscale

      function margin_value(side) result(ok)
      !< A margin after token `i` (left on its last token): `[at screen] N`, or nothing (computed).
      character(len=1), intent(in) :: side   !< `l`, `r`, `t` or `b`.
      logical                      :: ok     !< Well formed.
      logical                      :: screen !< `at screen`.
      real(R8P)                    :: v      !< Value.

      ok = .true.
      if (i >= size(tokens, kind=I4P)) then
         call self%figure%set_margin(side)
         return
      endif
      if (tokens(i + 1_I4P)%kind == TOKEN_COMMA) then
         call self%figure%set_margin(side)
         return
      endif
      screen = .false.
      if (keyword(tokens(i + 1_I4P)%text, 'screen', 2_I4P)) then
         ! gnuplot also reads `set lmargin screen X`, without `at`
         screen = .true.
         i = i + 1_I4P
      elseif (tokens(i + 1_I4P)%text == 'at') then
         if (i + 2_I4P > size(tokens, kind=I4P)) then
            call fail('set '//option//': at screen F expected', iostat, iomsg)
            ok = .false.
            return
         endif
         if (.not. keyword(tokens(i + 2_I4P)%text, 'screen', 2_I4P)) then
            call fail('set '//option//': at screen F expected (only screen)', iostat, iomsg)
            ok = .false.
            return
         endif
         screen = .true.
         i = i + 2_I4P
      endif
      ok = next_real(tokens, i, v, iostat, iomsg, self%symbols, host=self)
      if (.not. ok) then
         iomsg = 'set '//option//': '//iomsg
         return
      endif
      call self%figure%set_margin(side, value=v, screen=screen)
      endfunction margin_value

      function tics_add_after() result(yes)
      !< Whether an `add (LIST)` follows other tick options in the command (from token 3).
      logical      :: yes !< Found.
      integer(I4P) :: k   !< Token counter.

      yes = .false.
      do k = 3_I4P, size(tokens, kind=I4P) - 1_I4P
         if (tokens(k)%text /= 'add') cycle
         if (len(tokens(k + 1_I4P)%text) == 0) cycle
         if (tokens(k + 1_I4P)%text(1:1) == '(') yes = .true.
      enddo
      endfunction tics_add_after

      subroutine all_tics_option(scale_only)
      !< gnuplot `set tics [mirror|nomirror] [in|out] [scale MAJOR[,MINOR]|default] [border]`: the options of every axis
      !< (scale also the color box's); bare, the x and y ticks on. `set ticscale MAJOR [MINOR]` (`scale_only`) its scale.
      logical, intent(in)  :: scale_only !< `set ticscale`.
      real(R8P)            :: scale(2)   !< Tick scale.
      type(token_object), allocatable :: toks(:) !< Tokens, `scale` put first for ticscale.
      logical              :: scaled     !< A scale given.
      type(tics_object)    :: labels     !< The label options read (offset, color).
      character(len=:), allocatable :: fmt !< `format "..."`, unallocated if not given.
      logical              :: styled     !< Label options given.

      toks = tokens
      scaled = .false.
      styled = .false.
      associate(panel => self%figure%panels(self%figure%current))
         if (size(toks) == 1) then
            if (scale_only) then
               call fail('set ticscale: a scale is expected', iostat, iomsg)
               return
            endif
            call panel%xaxis%tics%enable
            call panel%yaxis%tics%enable
            return
         endif
         if (scale_only) toks(1)%text = 'scale'
         i = merge(1_I4P, 2_I4P, scale_only)
         do while (i <= size(toks, kind=I4P))
            if (toks(i)%kind == TOKEN_WORD .and. keyword(toks(i)%text, 'scale', 2_I4P)) then
               if (.not. scale_values(toks, i, scale)) return
               scaled = .true.
            elseif (toks(i)%kind == TOKEN_WORD .and. is_word(toks(i)%text, 'mirror nomirror')) then
               panel%xaxis%tics%mirror = toks(i)%text == 'mirror'
               panel%yaxis%tics%mirror = toks(i)%text == 'mirror'
               panel%x2axis%tics%mirror = toks(i)%text == 'mirror'
               panel%y2axis%tics%mirror = toks(i)%text == 'mirror'
               panel%cbaxis%tics%mirror = toks(i)%text == 'mirror'
            elseif (toks(i)%kind == TOKEN_WORD .and. is_word(toks(i)%text, 'in out')) then
               ! every axis, the color box's too (drawn outward on a vector device's default box)
               panel%xaxis%tics%out = toks(i)%text == 'out'
               panel%yaxis%tics%out = toks(i)%text == 'out'
               panel%x2axis%tics%out = toks(i)%text == 'out'
               panel%y2axis%tics%out = toks(i)%text == 'out'
               panel%cbaxis%tics%out = toks(i)%text == 'out'
            elseif (toks(i)%kind == TOKEN_WORD .and. is_word(toks(i)%text, 'axis border')) then
               ! on the zero axes, or on the border
               panel%xaxis%tics%on_axis = toks(i)%text == 'axis'
               panel%yaxis%tics%on_axis = toks(i)%text == 'axis'
            elseif (toks(i)%kind == TOKEN_WORD .and. (keyword(toks(i)%text, 'rangelimited', 10_I4P) .or. &
                                                      keyword(toks(i)%text, 'norangelimited', 12_I4P))) then
               ! the ticks (and the border sides) within the data ranges; gnuplot's rangelimit$ed
               panel%xaxis%tics%rangelimited = toks(i)%text(1:2) /= 'no'
               panel%yaxis%tics%rangelimited = toks(i)%text(1:2) /= 'no'
               panel%x2axis%tics%rangelimited = toks(i)%text(1:2) /= 'no'
               panel%y2axis%tics%rangelimited = toks(i)%text(1:2) /= 'no'
            elseif (toks(i)%kind == TOKEN_WORD .and. (toks(i)%text == 'rotate' .or. toks(i)%text == 'norotate')) then
               ! the x, x2, y and y2 labels turned (`rotate` 90 degrees, `rotate by A`), as `set xtics rotate`...
               block
                  real(R8P) :: angle !< Angle [deg].
                  logical   :: by    !< `rotate by A`.

                  angle = merge(90.0_R8P, 0.0_R8P, toks(i)%text == 'rotate')
                  by = .false.
                  if (toks(i)%text == 'rotate' .and. i + 1_I4P < size(toks, kind=I4P)) then
                     if (toks(i + 1_I4P)%text == 'by') then
                        i = i + 1_I4P
                        if (.not. next_real(toks, i, angle, iostat, iomsg, self%symbols, host=self)) return
                        by = .true.
                     endif
                  endif
                  panel%xaxis%tics%rotate = angle
                  panel%x2axis%tics%rotate = angle
                  panel%yaxis%tics%rotate = angle
                  panel%y2axis%tics%rotate = angle
                  ! y labels: `rotate` upward and centred, `rotate by A` right-justified (y2: left)
                  panel%yaxis%tics%justify = trim(merge('center', '      ', angle /= 0.0_R8P .and. .not. by))
                  panel%y2axis%tics%justify = panel%yaxis%tics%justify
               endblock
            elseif (toks(i)%kind == TOKEN_WORD .and. toks(i)%text == 'nooffset') then
               panel%xaxis%tics%offset = 0.0_R8P
               panel%yaxis%tics%offset = 0.0_R8P
               panel%x2axis%tics%offset = 0.0_R8P
               panel%y2axis%tics%offset = 0.0_R8P
            elseif (label_option(toks, i, labels, fmt)) then
               if (iostat /= 0_I4P) return
               styled = .true.
            elseif (toks(i)%kind == TOKEN_WORD .and. is_word(toks(i)%text, 'noenhanced enhanced')) then
               ! the tick labels as they are, or as enhanced text
               panel%xaxis%tics%plain = toks(i)%text == 'noenhanced'
               panel%yaxis%tics%plain = toks(i)%text == 'noenhanced'
               panel%x2axis%tics%plain = toks(i)%text == 'noenhanced'
               panel%y2axis%tics%plain = toks(i)%text == 'noenhanced'
               panel%cbaxis%tics%plain = toks(i)%text == 'noenhanced'
            elseif (toks(i)%kind == TOKEN_WORD .and. is_word(toks(i)%text, 'front back')) then
               ! gnuplot's grid_tics_in_front: the grid (and ticks) over the data, as `set grid front`
               panel%grid_front = toks(i)%text == 'front'
            elseif (toks(i)%kind == TOKEN_WORD .and. verify(toks(i)%text(1:1), '0123456789.') == 0) then
               ! gnuplot `set tics INCR`: the step of every axis, which axes show ticks unchanged
               block
                  character(len=:), allocatable :: message !< Step problem.
                  real(R8P)                     :: v       !< Step.

                  if (.not. to_number(toks(i)%text, v)) then
                     call fail('set tics: a number expected, found "'//toks(i)%text//'"', iostat, iomsg)
                     return
                  endif
                  message = ''
                  if (panel%xaxis%tics%mode /= TICS_NONE) call panel%xaxis%tics%set_fixed(toks(i)%text, '', '', message)
                  if (panel%yaxis%tics%mode /= TICS_NONE .and. len(message) == 0) &
                     call panel%yaxis%tics%set_fixed(toks(i)%text, '', '', message)
                  if (panel%x2axis%tics%mode /= TICS_NONE .and. len(message) == 0) &
                     call panel%x2axis%tics%set_fixed(toks(i)%text, '', '', message)
                  if (panel%y2axis%tics%mode /= TICS_NONE .and. len(message) == 0) &
                     call panel%y2axis%tics%set_fixed(toks(i)%text, '', '', message)
                  if (len(message) > 0) then
                     call fail('set tics: '//message, iostat, iomsg)
                     return
                  endif
               endblock
            else
               call fail('set tics: supported options are mirror, nomirror, in, out, scale, axis, border, '// &
                         'rangelimited, format, font, offset, textcolor and noenhanced, not "'//toks(i)%text//'"', &
                         iostat, iomsg)
               return
            endif
            i = i + 1_I4P
         enddo
         if (scaled) then
            panel%xaxis%tics%scale = scale
            panel%yaxis%tics%scale = scale
            panel%x2axis%tics%scale = scale
            panel%y2axis%tics%scale = scale
            panel%cbaxis%tics%scale = scale
         endif
         ! the label options of every axis
         if (styled) then
            if (allocated(fmt)) then
               ! gnuplot's `format ""`: no labels (a blank one each), as `set format x ""`; on every axis, z too
               if (len(fmt) == 0) fmt = ' '
               panel%xaxis%tics%format = fmt
               panel%yaxis%tics%format = fmt
               panel%x2axis%tics%format = fmt
               panel%y2axis%tics%format = fmt
               panel%cbaxis%tics%format = fmt
               panel%zaxis%tics%format = fmt
            endif
            ! the options given only
            if (offset_given(toks)) then
               panel%xaxis%tics%offset = labels%offset
               panel%yaxis%tics%offset = labels%offset
               panel%x2axis%tics%offset = labels%offset
               panel%y2axis%tics%offset = labels%offset
               panel%cbaxis%tics%offset = labels%offset
            endif
            if (len_trim(labels%color) > 0) then
               panel%xaxis%tics%color = labels%color
               panel%yaxis%tics%color = labels%color
               panel%x2axis%tics%color = labels%color
               panel%y2axis%tics%color = labels%color
               panel%cbaxis%tics%color = labels%color
            endif
            if (labels%font%is_set()) then
               panel%xaxis%tics%font = labels%font
               panel%yaxis%tics%font = labels%font
               panel%x2axis%tics%font = labels%font
               panel%y2axis%tics%font = labels%font
               panel%cbaxis%tics%font = labels%font
               panel%ttics%font = labels%font
            endif
         endif
         ! gnuplot's set_tic_prop: the x and y ticks turned off are on again (on the border) after any option
         if (.not. scale_only) then
            call panel%xaxis%tics%enable
            call panel%yaxis%tics%enable
         endif
      endassociate
      endsubroutine all_tics_option

      function scale_values(toks, k, scale) result(ok)
      !< `scale MAJOR[,MINOR]` or `scale default` at token `k` (left on its last token): the tick lengths in major lengths,
      !< MINOR half MAJOR if absent, as gnuplot; default 1, 0.5.
      type(token_object), intent(in)    :: toks(:)  !< Tokens.
      integer(I4P),       intent(inout) :: k        !< Token counter.
      real(R8P),          intent(inout) :: scale(2) !< Tick scale.
      logical                           :: ok       !< Well formed.
      real(R8P)                         :: v        !< A number.

      ok = .false.
      if (k >= size(toks, kind=I4P)) then
         call fail('set '//option//': scale needs MAJOR[,MINOR] or default', iostat, iomsg)
         return
      endif
      if (toks(k + 1_I4P)%text == 'default') then
         scale = [1.0_R8P, 0.5_R8P]
         k = k + 1_I4P
         ok = .true.
         return
      endif
      if (.not. to_number(toks(k + 1_I4P)%text, v) .or. v < 0.0_R8P) then
         call fail('set '//option//': scale needs MAJOR[,MINOR] or default, not "'//toks(k + 1_I4P)%text//'"', iostat, &
                   iomsg)
         return
      endif
      k = k + 1_I4P
      scale = [v, 0.5_R8P * v]
      if (k + 1_I4P < size(toks, kind=I4P)) then
         if (toks(k + 1_I4P)%kind == TOKEN_COMMA) then
            if (.not. to_number(toks(k + 2_I4P)%text, v) .or. v < 0.0_R8P) then
               call fail('set '//option//': scale needs MAJOR[,MINOR], not "'//toks(k + 2_I4P)%text//'"', iostat, iomsg)
               return
            endif
            scale(2) = v
            k = k + 2_I4P
         endif
      endif
      ok = .true.
      endfunction scale_values

      function offset_given(toks) result(yes)
      !< Whether the command tokens hold `offset` or `nooffset`.
      type(token_object), intent(in) :: toks(:) !< Command tokens.
      logical                        :: yes     !< Found.
      integer(I4P)                   :: k       !< Counter.

      yes = .false.
      do k = 1_I4P, size(toks, kind=I4P)
         if (toks(k)%text == 'offset' .or. toks(k)%text == 'nooffset') yes = .true.
      enddo
      endfunction offset_given

      function label_option(toks, i, tics, fmt) result(handled)
      !< The tick label options of `set xtics` and `set tics` at `toks(i)`, `i` left on their last token: `format "f"`
      !< (`fmt`, checked: a number or a time format), `font "f"` (the labels' font), `offset X[,Y]`
      !< (characters, y up) and `nooffset`, `textcolor|tc COLOR`. False if `toks(i)` is none of them; an error sets
      !< `iostat`.
      type(token_object),            intent(in)    :: toks(:) !< Option tokens.
      integer(I4P),                  intent(inout) :: i       !< Token counter.
      type(tics_object),             intent(inout) :: tics    !< Axis tick settings.
      character(len=:), allocatable, intent(inout) :: fmt     !< Label format read.
      logical                                      :: handled !< An option of the labels.
      type(token_object), allocatable              :: copy(:) !< Tokens with `lc` for the color word.
      type(line_style_object)                      :: probe   !< Color read.
      character(len=:), allocatable                :: text    !< A string.
      real(R8P)                                    :: v(2)    !< Offset.

      handled = .false.
      if (toks(i)%kind /= TOKEN_WORD) return
      handled = .true.
      if (toks(i)%text == 'format') then
         if (i == size(toks, kind=I4P)) then
            call fail('set '//option//': format needs a string', iostat, iomsg)
            return
         endif
         i = i + 1_I4P
         if (.not. string_expression(self, toks, i, text, iostat, iomsg)) then
            iomsg = 'set '//option//': format: '//iomsg
            return
         endif
         if (len(text) > 0) then
            if (len(format_check(text)) > 0 .and. len(time_format_check(text)) > 0) then
               call fail('set '//option//': format: '//format_check(text), iostat, iomsg)
               return
            endif
         endif
         fmt = text
      elseif (toks(i)%text == 'font') then
         ! the labels' font (gnuplot `set xtics font ",8"`)
         if (.not. font_spec(self, toks, i, tics%font, iostat, iomsg)) then
            iomsg = 'set '//option//': '//iomsg
            return
         endif
      elseif (toks(i)%text == 'offset') then
         if (.not. next_real(toks, i, v(1), iostat, iomsg, self%symbols, host=self)) then
            iomsg = 'set '//option//': offset: '//iomsg
            return
         endif
         v(2) = 0.0_R8P
         if (i < size(toks, kind=I4P)) then
            if (toks(i + 1_I4P)%kind == TOKEN_COMMA) then
               i = i + 1_I4P
               if (.not. next_real(toks, i, v(2), iostat, iomsg, self%symbols, host=self)) then
                  iomsg = 'set '//option//': offset: '//iomsg
                  return
               endif
            endif
         endif
         tics%offset = v
      elseif (toks(i)%text == 'nooffset') then
         tics%offset = 0.0_R8P
      elseif (toks(i)%text == 'tc' .or. keyword(toks(i)%text, 'textcolor', 5_I4P)) then
         ! a line color, or `lt N` (linetype N's color, `set ytics tc lt 1`)
         block
            character(len=len(tics%color)) :: color !< Color read.

            color = tics%color
            if (.not. text_color(self, toks, i, color, iostat, iomsg)) then
               iomsg = 'set '//option//': textcolor: '//iomsg
               return
            endif
            tics%color = color
         endblock
      else
         handled = .false.
      endif
      endfunction label_option

      subroutine tics_option(tics, words)
      !< `set xtics|ytics|y2tics|cbtics [add] [auto|autofreq|STEP|START,STEP|START,STEP,END|("label" pos level, ...)]
      !< [mirror|nomirror] [in|out] [rotate [by ANGLE]|norotate] [left|right|center]`: without positions the last ones
      !< are kept, turning off ticks on (gnuplot); `auto` resets them. `out` (x, y, y2) points the ticks outward; `rotate`
      !< (x only) turns the labels, by 90 degrees right-justified, `rotate by ANGLE` left-justified unless justified.
      !< An explicit list replaces the ticks, with `add` it extends them (and an earlier list); positions without `add`
      !< forget an earlier list. `words` (the tics keyword and its arguments) replaces the option tokens.
      type(tics_object),  intent(inout)        :: tics     !< Axis tick settings.
      type(token_object), intent(in), optional :: words(:) !< Option tokens, if not the command ones.
      type(token_object), allocatable  :: args(:) !< Position tokens, mirror words removed.
      type(token_object), allocatable  :: toks(:) !< Option tokens.
      type(tic_item), allocatable      :: items(:) !< Explicit list items.
      character(len=:), allocatable    :: message !< Problem.
      character(len=:), allocatable    :: list    !< Explicit list, `(...)`, empty if none.
      logical                          :: ok      !< Well formed.
      logical                          :: add     !< `add`: extend the ticks.
      character(len=6)                 :: justify !< Justification given, blank if none.
      real(R8P)                        :: angle   !< Rotation angle [deg].
      logical, allocatable             :: mirror  !< Mirror setting, unallocated if not given.
      character(len=:), allocatable    :: fmt     !< `format "..."`, unallocated if not given.
      integer(I4P)                     :: n       !< Position tokens.
      integer(I4P)                     :: k       !< Position counter.
      real(R8P)                        :: v       !< Position value.
      integer(I4P)                     :: additive !< `nologscale` 1, `logscale` 0, neither -1.

      additive = -1_I4P
      if (present(words)) then
         toks = words
      else
         toks = tokens
      endif
      allocate(args(0))
      add = .false.
      list = ''
      justify = ''
      i = 2_I4P
      do while (i <= size(toks, kind=I4P))
         if (toks(i)%kind == TOKEN_WORD .and. any(toks(i)%text == ['in      ', 'out     ', 'rotate  ', 'norotate'])) then
            if (.not. (keyword(option, 'xtics', 3_I4P) .or. keyword(option, 'x2tics', 4_I4P) .or. &
                       keyword(option, 'rtics', 3_I4P) .or. keyword(option, 'ytics', 3_I4P) .or. &
                       keyword(option, 'y2tics', 4_I4P)) .and. &
                (toks(i)%text == 'rotate' .or. toks(i)%text == 'norotate')) then
               call fail('set '//option//': rotate is supported on xtics, x2tics, ytics, y2tics and rtics only', &
                         iostat, iomsg)
               return
            endif
            ! cbtics: in and out (outward ticks drawn on a vector device's default box, gnuplot's color.c)
            if (.not. any([keyword(option, 'xtics', 3_I4P), keyword(option, 'ytics', 3_I4P), keyword(option, 'y2tics', 4_I4P), &
                           keyword(option, 'x2tics', 4_I4P), keyword(option, 'ztics', 3_I4P), keyword(option, 'cbtics', 4_I4P)]) &
                .and. is_word(toks(i)%text, 'in out')) then
               call fail('set '//option//': in and out are supported on xtics, ytics, y2tics, x2tics, ztics and cbtics '// &
                         'only', iostat, iomsg)
               return
            endif
            select case (toks(i)%text)
            case ('in')
               tics%out = .false.
            case ('out')
               tics%out = .true.
            case ('norotate')
               tics%rotate = 0.0_R8P
               tics%justify = ''
            case default
               ! rotate: 90 degrees, right-justified below the plot, from the tick above it; rotate by ANGLE:
               ! left-justified (gnuplot); y and y2 labels: rotate reads upward centred on the tick (gnuplot's
               ! TEXT_VERTICAL), rotate by ANGLE right-justified (y2: left)
               tics%rotate = 90.0_R8P
               tics%justify = trim(merge('     ', 'right', keyword(option, 'x2tics', 4_I4P)))
               if (keyword(option, 'ytics', 3_I4P) .or. keyword(option, 'y2tics', 4_I4P)) tics%justify = 'center'
               if (i < size(toks, kind=I4P)) then
                  if (toks(i + 1_I4P)%text == 'by') then
                     if (i + 2_I4P > size(toks, kind=I4P)) then
                        call fail('set '//option//': rotate by needs an angle', iostat, iomsg)
                        return
                     endif
                     if (.not. to_number(toks(i + 2_I4P)%text, angle)) then
                        call fail('set '//option//': rotate by needs an angle, not "'//toks(i + 2_I4P)%text//'"', &
                                  iostat, iomsg)
                        return
                     endif
                     tics%rotate = angle
                     tics%justify = ''
                     i = i + 2_I4P
                  endif
               endif
            endselect
         elseif (toks(i)%kind == TOKEN_WORD .and. any(toks(i)%text == ['left  ', 'right ', 'center'])) then
            justify = toks(i)%text
         elseif (toks(i)%kind == TOKEN_WORD .and. keyword(toks(i)%text, 'scale', 2_I4P)) then
            if (.not. scale_values(toks, i, tics%scale)) return
         elseif (toks(i)%kind == TOKEN_WORD .and. keyword(toks(i)%text, 'mirror', 3_I4P)) then
            mirror = .true.
         elseif (toks(i)%kind == TOKEN_WORD .and. keyword(toks(i)%text, 'nomirror', 4_I4P)) then
            mirror = .false.
         elseif (toks(i)%kind == TOKEN_WORD .and. keyword(toks(i)%text, 'geographic', 3_I4P)) then
            ! gnuplot `set xtics geographic`: the labels in degrees, minutes, seconds by the format (`%D %M %S %E %N`)
            tics%geographic = .true.
         elseif (toks(i)%kind == TOKEN_WORD .and. (keyword(toks(i)%text, 'timedate', 4_I4P) .or. &
                                                  toks(i)%text == 'numeric')) then
            tics%geographic = .false.
            ! gnuplot `set xtics time|timedate|numeric`: the axis ticked and labelled in time units, or not (as `set
            ! format x ... timedate`)
            block
               character(len=:), allocatable :: axis !< Axis name.

               axis = ''
               if (keyword(option, 'xtics', 3_I4P)) axis = 'x'
               if (keyword(option, 'ytics', 3_I4P)) axis = 'y'
               if (keyword(option, 'y2tics', 4_I4P)) axis = 'y2'
               if (keyword(option, 'x2tics', 4_I4P)) axis = 'x2'
               if (len(axis) == 0) then
                  call fail('set '//option//': time and numeric apply to x, y, x2 and y2', iostat, iomsg)
                  return
               endif
               call self%figure%set_time_axes(axis, on=toks(i)%text /= 'numeric')
            endblock
         elseif (toks(i)%kind == TOKEN_WORD .and. keyword(toks(i)%text, 'logscale', 3_I4P)) then
            ! gnuplot's logscale tic series: the step a factor on a log axis (the default)
            additive = 0_I4P
         elseif (toks(i)%kind == TOKEN_WORD .and. keyword(toks(i)%text, 'nologscale', 5_I4P)) then
            ! an additive step on a log axis
            additive = 1_I4P
         elseif (toks(i)%kind == TOKEN_WORD .and. toks(i)%text == 'add') then
            add = .true.
         elseif (toks(i)%kind == TOKEN_WORD .and. is_word(toks(i)%text, 'noenhanced enhanced')) then
            ! the labels as they are, or as enhanced text
            tics%plain = toks(i)%text == 'noenhanced'
         elseif (label_option(toks, i, tics, fmt)) then
            if (iostat /= 0_I4P) return
         elseif (toks(i)%kind == TOKEN_WORD .and. is_word(toks(i)%text, 'axis border')) then
            ! on the zero axis of the other coordinate, or on the border
            tics%on_axis = toks(i)%text == 'axis'
         elseif (toks(i)%kind == TOKEN_WORD .and. (keyword(toks(i)%text, 'rangelimited', 10_I4P) .or. &
                                                   keyword(toks(i)%text, 'norangelimited', 12_I4P))) then
            ! the ticks (and the border side) within the data range; gnuplot's rangelimit$ed
            tics%rangelimited = toks(i)%text(1:2) /= 'no'
         elseif (toks(i)%kind == TOKEN_WORD .and. toks(i)%text(1:min(1, len(toks(i)%text))) == '(') then
            if (len(list) > 0) then
               call fail('set '//option//': one list of ticks is expected', iostat, iomsg)
               return
            endif
            list = toks(i)%text
         else
            call push(args, toks(i))
         endif
         i = i + 1_I4P
      enddo
      if (allocated(fmt)) then
         ! `format ""`: no labels, as gnuplot (a blank one each)
         if (len(fmt) == 0) fmt = ' '
         tics%format = fmt
      endif
      if (len_trim(justify) > 0) then
         ! the justification of the labels: of the rotated ones (gnuplot also moves the unrotated ones: read and
         ! kept for a rotation)
         tics%justify = justify
      endif
      n = size(args, kind=I4P)
      if (len(list) > 0) then
         if (n > 0_I4P) then
            call fail('set '//option//': a list of ticks with positions is not supported (set them apart, with add)', &
                      iostat, iomsg)
            return
         endif
         call list_items(list, items)
         if (iostat /= 0_I4P) return
         call tics%set_list(items, add)
         if (allocated(mirror)) tics%mirror = mirror
         return
      endif
      if (additive >= 0_I4P) tics%additive = additive == 1_I4P
      if (n == 0_I4P) then
         if (allocated(mirror)) tics%mirror = mirror
         call tics%enable
         return
      endif
      ! an expression written with blanks is several words: one argument (`set ytics 0, ymax / 10.0, ymax`)
      block
         type(token_object), allocatable :: merged(:) !< Arguments, the words between commas joined.
         character(len=:), allocatable   :: joined    !< Words joined.
         integer(I4P)                    :: a         !< Argument counter.

         allocate(merged(0))
         do a = 1_I4P, n
            if (size(merged) > 0 .and. args(a)%kind == TOKEN_WORD) then
               if (merged(size(merged))%kind == TOKEN_WORD) then
                  ! through a temporary: nvfortran 26.9 corrupts `c%text = c%text//...` (its bug 1)
                  joined = merged(size(merged))%text//' '//args(a)%text
                  merged(size(merged))%text = joined
                  cycle
               endif
            endif
            call push(merged, args(a))
         enddo
         args = merged
         n = size(args, kind=I4P)
      endblock
      ok = mod(n, 2_I4P) == 1_I4P .and. n <= 5_I4P
      if (ok) ok = all(args(1:n:2)%kind == TOKEN_WORD .or. args(1:n:2)%kind == TOKEN_STRING)
      if (ok .and. n > 1_I4P) ok = all(args(2:n:2)%kind == TOKEN_COMMA)
      if (.not. ok) then
         call fail('set '//option//': supported forms are STEP, START,STEP, START,STEP,END and auto, with mirror or '// &
                   'nomirror', iostat, iomsg)
         return
      endif
      message = ''
      ! expressions (`7200*3`) and times (`"2024-03-01"`, read with the timefmt) as decimal texts
      do k = 1_I4P, n, 2_I4P
         if (k == 1_I4P .and. n == 1_I4P .and. keyword(args(1)%text, 'autofreq', 4_I4P)) exit
         if (args(k)%kind == TOKEN_STRING) args(k)%text = '"'//args(k)%text//'"'
         if (.not. to_number(args(k)%text, v)) then
            call range_value(self, args(k)%text, v, iostat, iomsg)
            if (iostat /= 0_I4P) then
               iomsg = 'set '//option//': '//iomsg
               return
            endif
            block
               integer(I8P) :: dn !< Mantissa.
               integer(I4P) :: de !< Exponent.

               call decimal_of(v, dn, de)
               ! a computed value to 12 significant digits: start, step and end then share one exact scale (mantissas
               ! below 1e15) even a decade or more apart (`set ytics 0, ymax / 10.0, ymax`)
               do while (abs(dn) >= 1000000000000_I8P)
                  dn = (dn + sign(5_I8P, dn)) / 10_I8P
                  de = de + 1_I4P
               enddo
               args(k)%text = decimal_str(dn, -de)
            endblock
         endif
      enddo
      ! positions without add forget an explicit list, as gnuplot
      if (.not. add) call tics%clear_list
      select case (n)
      case (1_I4P)
         if (keyword(args(1)%text, 'autofreq', 4_I4P)) then
            call tics%set_auto
         else
            call tics%set_fixed(args(1)%text, '', '', message)
         endif
      case (3_I4P)
         call tics%set_fixed(args(3)%text, args(1)%text, '', message)
      case default
         call tics%set_fixed(args(3)%text, args(1)%text, args(5)%text, message)
      endselect
      if (len(message) > 0) then
         call fail('set '//option//': '//message, iostat, iomsg)
         return
      endif
      if (allocated(mirror)) tics%mirror = mirror
      endsubroutine tics_option

      subroutine minor_option(tics)
      !< `set mxtics|mytics|my2tics|mcbtics [N|default|time N UNITS]`: N intervals between consecutive major ticks,
      !< gnuplot's automatic count without N; `default` restores the minor ticks by default (none, 2..9 on log axes);
      !< `time N UNITS` a minor tick every N time units (time axes).
      type(tics_object), intent(inout) :: tics !< Axis tick settings.
      integer(I4P)                     :: n    !< Intervals.
      integer(I4P)                     :: ios  !< Read status.

      tics%minor_count = 0_I4P
      tics%minor_unit = ''
      if (size(tokens) == 1) then
         tics%minor = MINOR_AUTO
         return
      endif
      if (tokens(2)%text == 'time') then
         ! `time N UNITS`: a minor tick every N units of a time axis (gnuplot 6.0)
         block
            character(len=:), allocatable :: unit !< Unit, plural.

            if (size(tokens) == 4) then
               if (verify(tokens(3)%text, '0123456789') == 0 .and. len(tokens(3)%text) <= 6) then
                  read(tokens(3)%text, *, iostat=ios) n
                  ! gnuplot's abbreviations: sec, min, hour, day, week, mon, year
                  unit = ''
                  if (len(tokens(4)%text) >= 3) then
                     select case (tokens(4)%text(1:3))
                     case ('sec')
                        unit = 'seconds'
                     case ('min')
                        unit = 'minutes'
                     case ('hou')
                        unit = 'hours'
                     case ('day')
                        unit = 'days'
                     case ('wee')
                        unit = 'weeks'
                     case ('mon')
                        unit = 'months'
                     case ('yea')
                        unit = 'years'
                     endselect
                  endif
                  if (ios == 0_I4P .and. n >= 1_I4P .and. is_word(unit, 'seconds minutes hours days weeks months years')) &
                     then
                     tics%minor = MINOR_NONE
                     tics%minor_count = n
                     tics%minor_unit = unit
                     return
                  endif
               endif
            endif
            call fail('set '//option//': time N seconds|minutes|hours|days|weeks|months|years is expected', iostat, &
                      iomsg)
            return
         endblock
      endif
      if (size(tokens) == 2 .and. tokens(2)%kind == TOKEN_WORD) then
         if (keyword(tokens(2)%text, 'default', 3_I4P)) then
            tics%minor = MINOR_DEFAULT
            return
         elseif (verify(tokens(2)%text, '0123456789') == 0 .and. len(tokens(2)%text) <= 6) then
            read(tokens(2)%text, *, iostat=ios) n
            if (ios == 0_I4P .and. n >= 1_I4P) then
               tics%minor = n
               return
            endif
         endif
      endif
      call fail('set '//option//': a number of intervals (a whole number from 1) or default is expected', iostat, iomsg)
      endsubroutine minor_option

      subroutine list_items(text, items)
      !< The items of the explicit tick list `text`, `({"label"} pos {level}, ...)`, comma separated (a trailing comma is
      !< allowed): the position a constant expression, the level 1 for a minor tick (others are major), as gnuplot.
      character(len=*),            intent(in)  :: text     !< List, parentheses included.
      type(tic_item), allocatable, intent(out) :: items(:) !< Items.
      type(tic_item)                           :: item     !< Current item.
      character(len=:), allocatable            :: body     !< List without its parentheses.
      character(len=:), allocatable            :: entry    !< Current item text.
      character(len=:), allocatable            :: rest     !< Item text after the label.
      character(len=1)                         :: quote    !< Open quote, blank if none.
      integer(I4P)                             :: depth    !< Parenthesis depth.
      integer(I4P)                             :: start    !< Item start.
      integer(I4P)                             :: k        !< Character counter.
      integer(I4P)                             :: close    !< Closing quote of the label.

      allocate(items(0))
      if (text(len(text):len(text)) /= ')') then
         call fail('set '//option//': the list of ticks "'//text//'" is not closed', iostat, iomsg)
         return
      endif
      body = text(2:len(text) - 1)
      ! `()`: an empty list, no ticks (gnuplot's `set xtics ()`)
      if (len_trim(body) == 0) return
      quote = ' '
      depth = 0_I4P
      start = 1_I4P
      do k = 1_I4P, len(body, kind=I4P) + 1_I4P
         if (k <= len(body, kind=I4P)) then
            if (quote /= ' ') then
               if (body(k:k) == quote) quote = ' '
               cycle
            elseif (body(k:k) == '"' .or. body(k:k) == "'") then
               quote = body(k:k)
               cycle
            elseif (body(k:k) == '(') then
               depth = depth + 1_I4P
               cycle
            elseif (body(k:k) == ')') then
               depth = depth - 1_I4P
               cycle
            elseif (body(k:k) /= ',' .or. depth > 0_I4P) then
               cycle
            endif
         endif
         entry = trim(adjustl(body(start:k - 1_I4P)))
         start = k + 1_I4P
         if (len(entry) == 0) then
            ! a trailing comma, as gnuplot; an empty item elsewhere is an error
            if (k > len(body, kind=I4P) .and. size(items) > 0) exit
            call fail('set '//option//': empty item in the list of ticks "'//text//'"', iostat, iomsg)
            return
         endif
         item%labelled = entry(1:1) == '"' .or. entry(1:1) == "'"
         item%label = ''
         rest = entry
         if (item%labelled) then
            close = index(entry(2:), entry(1:1), kind=I4P) + 1_I4P
            if (close == 1_I4P) then
               call fail('set '//option//': unclosed label in "'//entry//'"', iostat, iomsg)
               return
            endif
            item%label = entry(2:close - 1_I4P)
            rest = trim(adjustl(entry(close + 1_I4P:)))
         else
            ! a label as a string expression, gnuplot's (sprintf("%d", i) i): the first part ending an expression
            ! before a blank whose value is a string
            call expression_label(entry, item, rest)
            if (iostat /= 0_I4P) return
         endif
         call item_position(rest, item)
         if (iostat /= 0_I4P) return
         call push(items, item)
      enddo
      endsubroutine list_items

      subroutine expression_label(text, item, rest)
      !< The label of a list item `text` given by a string expression (`sprintf("%d", i) i`, a string variable): the
      !< first part of `text` ending an expression before a blank (no operator on either side) whose value is a string;
      !< `rest` the text after it, all of `text` when there is none.
      character(len=*),              intent(in)    :: text  !< Item text.
      type(tic_item),                intent(inout) :: item  !< Item.
      character(len=:), allocatable, intent(out)   :: rest  !< Position and level.
      character(len=*), parameter                  :: OPERATORS = '.+-*/%?:<>=!&|^~,' !< Operator characters.
      type(value_object)                           :: v     !< Value of a part.
      character(len=:), allocatable                :: msg   !< Error of a part.
      character(len=1)                             :: quote !< Open quote, blank if none.
      integer(I4P)                                 :: depth !< Bracket depth.
      integer(I4P)                                 :: b     !< Character counter.
      integer(I4P)                                 :: after !< First non-blank after a blank.
      integer(I4P)                                 :: status !< Status of a part.

      rest = text
      quote = ' '
      depth = 0_I4P
      do b = 1_I4P, len(text, kind=I4P)
         if (quote /= ' ') then
            if (text(b:b) == quote) quote = ' '
            cycle
         endif
         select case (text(b:b))
         case ('"', "'")
            quote = text(b:b)
         case ('(', '[', '{')
            depth = depth + 1_I4P
         case (')', ']', '}')
            depth = depth - 1_I4P
         case (' ')
            if (depth /= 0_I4P .or. b == 1_I4P) cycle
            if (text(b - 1_I4P:b - 1_I4P) == ' ' .or. scan(text(b - 1_I4P:b - 1_I4P), OPERATORS) > 0) cycle
            after = verify(text(b:), ' ', kind=I4P)
            if (after == 0_I4P) exit
            after = b + after - 1_I4P
            if (scan(text(after:after), OPERATORS) > 0) cycle
            call self%symbols%evaluate_constant(text(1:b - 1_I4P), v, status, msg, &
                                                degrees=self%figure%panels(self%figure%current)%degrees, host=self)
            if (status == 0_I4P .and. v%is_string) then
               item%labelled = .true.
               item%label = v%s
               rest = trim(adjustl(text(after:)))
               return
            endif
         endselect
      enddo
      endsubroutine expression_label

      subroutine item_position(text, item)
      !< Position and level of a list item from `text`, `pos {level}`: the whole text is the position if it is a valid
      !< expression, else its last word is the level.
      character(len=*), intent(in)    :: text  !< Position and level.
      type(tic_item),   intent(inout) :: item  !< Item.
      character(len=:), allocatable   :: first !< Message of the whole text as a position.
      real(R8P)                       :: v     !< Value.
      integer(I4P)                    :: blank !< Last blank.
      integer(I4P)                    :: level !< Level.
      integer(I4P)                    :: ios   !< Read status.

      if (len(text) == 0) then
         call fail('set '//option//': a list item needs a position', iostat, iomsg)
         return
      endif
      item%major = .true.
      call self%symbols%constant(text, v, iostat, iomsg, degrees=self%figure%panels(self%figure%current)%degrees, host=self)
      if (iostat == 0_I4P) then
         item%value = v
         return
      endif
      first = iomsg
      blank = index(text, ' ', back=.true., kind=I4P)
      if (blank > 0_I4P) then
         read(text(blank + 1_I4P:), *, iostat=ios) level
         if (ios == 0_I4P .and. verify(text(blank + 1_I4P:), '0123456789') == 0) then
            call self%symbols%constant(trim(text(1:blank - 1_I4P)), v, iostat, iomsg, &
                                       degrees=self%figure%panels(self%figure%current)%degrees, host=self)
            if (iostat == 0_I4P) then
               item%value = v
               item%major = level /= 1_I4P
               return
            endif
         endif
      endif
      iostat = 1_I4P
      iomsg = 'set '//option//': list item "'//text//'": '//first
      endsubroutine item_position

      subroutine format_option
      !< `set format [x|y|y2|cb|x2|xy...] ["format"] [timedate|numeric]` (all axes by default): no format restores the
      !< default labels; a time format (`%H:%M`) labels time axes; `timedate` makes the axes time axes (ticks and
      !< labels, the data read as numbers), `numeric` numeric ones.
      character(len=:), allocatable :: axes    !< Axes letters.
      character(len=:), allocatable :: format  !< Label format.
      character(len=:), allocatable :: message !< Problem.
      character(len=:), allocatable :: kind    !< `timedate`, `numeric` or empty.
      logical                       :: zaxis   !< The z axis named (splot's): its format set apart.

      axes = 'xyy2cbx2'
      zaxis = .true.
      format = ''
      i = 2_I4P
      ! a lone word before the format names the axes
      if (i < size(tokens, kind=I4P)) then
         if (tokens(i)%kind == TOKEN_WORD .and. expression_end(tokens, i) == i) then
            axes = tokens(i)%text
            zaxis = index(axes, 'z') > 0
            if (zaxis) axes = axes(1:index(axes, 'z') - 1)//axes(index(axes, 'z') + 1:)
            if (len(axes) == 0 .and. zaxis) axes = 'z'
            if (axes == 'z' .and. tokens(i)%text /= 'z') axes = 'zz'
            if (axes == 'z') then
               continue
            elseif (.not. valid_axes(axes)) then
               call fail('set format: axes must be among x, y, y2, cb, x2 (e.g. y or xy2), not "'//axes//'"', iostat, iomsg)
               return
            endif
            i = i + 1_I4P
         endif
      elseif (i == size(tokens, kind=I4P)) then
         if (tokens(i)%kind == TOKEN_WORD .and. valid_axes(tokens(i)%text)) then
            axes = tokens(i)%text
            zaxis = .false.
            i = i + 1_I4P
         elseif (tokens(i)%kind == TOKEN_WORD .and. tokens(i)%text == 'z') then
            axes = 'z'
            i = i + 1_I4P
         endif
      endif
      if (i <= size(tokens, kind=I4P)) then
         ! a string expression: "%.1f", fmt, "%" . ".1f"
         if (.not. string_expression(self, tokens, i, format, iostat, iomsg)) then
            iomsg = 'set format: '//iomsg
            return
         endif
         kind = ''
         if (i + 1_I4P == size(tokens, kind=I4P)) then
            if (is_word(tokens(i + 1_I4P)%text, 'timedate numeric')) then
               kind = tokens(i + 1_I4P)%text
               i = i + 1_I4P
            elseif (keyword(tokens(i + 1_I4P)%text, 'geographic', 3_I4P)) then
               kind = 'geographic'
               i = i + 1_I4P
            endif
         endif
         if (i < size(tokens, kind=I4P)) then
            call fail('set format: unexpected "'//tokens(i + 1_I4P)%text//'" after the format', iostat, iomsg)
            return
         endif
         ! gnuplot's `set format x ""`: no labels (a blank one each); `set format x` alone restores the default
         if (len(format) == 0) format = ' '
         if (len(format) > 0) then
            ! a time format only for time axes (`%d` is a day there, not an integer)
            message = format_check(format)
            if (len(message) > 0 .and. (kind == 'timedate' .or. time_axes(axes))) then
               if (len(time_format_check(format)) == 0) message = ''
            endif
            ! a geographic format (`%D %M %S %E %N`, gnuplot's gstrdms) on geographic axes
            if (len(message) > 0 .and. (kind == 'geographic' .or. geographic_axes(axes))) message = ''
            if (len(message) > 0) then
               call fail('set format: '//message, iostat, iomsg)
               return
            endif
         endif
         if (kind == 'geographic') then
            call set_geographic(axes, .true.)
         elseif (len(kind) > 0) then
            call set_geographic(axes, .false.)
            if (axes == 'xyy2cbx2') axes = 'xyy2x2'
            if (index(axes, 'cb') > 0) then
               call fail('set format: the color axis is not a time axis', iostat, iomsg)
               return
            endif
            call self%figure%set_time_axes(axes, on=kind == 'timedate')
         endif
      endif
      if (zaxis) self%figure%panels(self%figure%current)%zaxis%tics%format = format
      if (axes /= 'z') call self%figure%set_format(format, axes)
      endsubroutine format_option

      function geographic_axes(names) result(geo)
      !< Whether one of the axes `names` labels its ticks in degrees, minutes, seconds (`set xtics geographic`).
      character(len=*), intent(in)  :: names    !< Axes names.
      logical                       :: geo      !< A geographic axis named.
      character(len=:), allocatable :: bad      !< Unknown name.
      logical                       :: named(5) !< x, y, y2, cb, x2 named.

      call axes_names(names, named(1), named(2), named(3), bad, cb=named(4), x2=named(5))
      associate(panel => self%figure%panels(self%figure%current))
         geo = (named(1) .and. panel%xaxis%tics%geographic) .or. (named(2) .and. panel%yaxis%tics%geographic) .or. &
               (named(3) .and. panel%y2axis%tics%geographic) .or. (named(4) .and. panel%cbaxis%tics%geographic) .or. &
               (named(5) .and. panel%x2axis%tics%geographic)
      endassociate
      endfunction geographic_axes

      subroutine set_geographic(names, on)
      !< The axes `names` labelled in degrees, minutes, seconds (gnuplot's tictype DT_DMS), or not.
      character(len=*), intent(in)  :: names    !< Axes names.
      logical,          intent(in)  :: on       !< Geographic.
      character(len=:), allocatable :: bad      !< Unknown name.
      logical                       :: named(5) !< x, y, y2, cb, x2 named.

      call axes_names(names, named(1), named(2), named(3), bad, cb=named(4), x2=named(5))
      associate(panel => self%figure%panels(self%figure%current))
         if (named(1)) panel%xaxis%tics%geographic = on
         if (named(2)) panel%yaxis%tics%geographic = on
         if (named(3)) panel%y2axis%tics%geographic = on
         if (named(4)) panel%cbaxis%tics%geographic = on
         if (named(5)) panel%x2axis%tics%geographic = on
      endassociate
      endsubroutine set_geographic

      function time_axes(names) result(time)
      !< Whether one of the axes `names` (`x`, `y`, `y2`, `x2` concatenated) is a time axis (`set xdata time`, `set
      !< format ... timedate`).
      character(len=*), intent(in)  :: names   !< Axes names.
      logical                       :: time    !< A time axis named.
      character(len=:), allocatable :: bad     !< Unknown name.
      logical                       :: named(5) !< x, y, y2, cb, x2 named.

      call axes_names(names, named(1), named(2), named(3), bad, cb=named(4), x2=named(5))
      associate(panel => self%figure%panels(self%figure%current))
         time = (named(1) .and. panel%xaxis%time) .or. (named(2) .and. panel%yaxis%time) .or. &
                (named(3) .and. panel%y2axis%time) .or. (named(5) .and. panel%x2axis%time)
      endassociate
      endfunction time_axes

   endsubroutine set_axes_command
endmodule foresight_script_set_axes
