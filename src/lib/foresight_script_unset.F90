!< foresight_script_unset, `unset` command dispatcher for foresight_script.
module foresight_script_unset
!< foresight_script_unset, `unset` command dispatcher for foresight_script.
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
use foresight_script_annotations, only : annotation_option, wall_option

implicit none
private
public :: script_unset_command

contains
   recursive subroutine script_unset_command(self, tokens, iostat, iomsg)
   !< `unset` options.
   class(script_state),          intent(inout) :: self      !< Interpreter.
   type(token_object),            intent(in)    :: tokens(:) !< Option tokens.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   character(len=:), allocatable                :: option    !< Option word.
   character(len=:), allocatable                :: axes      !< Axes letters.
   logical                                      :: ok        !< Supported sub-option.

   iostat = 0_I4P
   iomsg = ''
   if (size(tokens) == 0) then
      call fail('unset: missing option', iostat, iomsg)
      return
   endif
   option = tokens(1)%text
   if (option == 'paxis') then
      block
         real(R8P) :: v !< Axis number.

         ok = .false.
         if (size(tokens) == 3) then
            if (to_number(tokens(2)%text, v) .and. keyword(tokens(3)%text, 'tics', 3_I4P)) ok = v >= 1.0_R8P .and. &
                                                                                             v <= 1000.0_R8P .and. v == aint(v)
         endif
         if (.not. ok) then
            call fail('unset paxis: N tics expected', iostat, iomsg)
            return
         endif
         call self%figure%set_paxis(int(v, I4P), tics=.false.)
      endblock
      return
   elseif (keyword(option, 'logscale', 3_I4P) .and. size(tokens) == 2) then
      if (index(tokens(2)%text, 'z') > 0) then
         ! the z axis (splot's) apart from the others
         self%figure%panels(self%figure%current)%zaxis%log = .false.
         if (len(tokens(2)%text) == 1) return
         block
            type(token_object), allocatable :: rest(:) !< The other axes.

            rest = tokens
            rest(2)%text = rest(2)%text(1:index(rest(2)%text, 'z') - 1)//rest(2)%text(index(rest(2)%text, 'z') + 1:)
            if (.not. axes_argument(rest, axes, iostat, iomsg)) return
         endblock
         call self%figure%unset_logscale(axes)
         return
      endif
      if (tokens(2)%text == 'r') then
         self%figure%panels(self%figure%current)%raxis%log = .false.
         return
      endif
      if (.not. axes_argument(tokens, axes, iostat, iomsg)) return
      call self%figure%unset_logscale(axes)
      return
   elseif (keyword(option, 'logscale', 3_I4P)) then
      if (size(tokens) >= 2) then
         if (index(tokens(2)%text, 'z') > 0) then
            self%figure%panels(self%figure%current)%zaxis%log = .false.
            if (len(tokens(2)%text) == 1) return
            block
               type(token_object), allocatable :: rest(:) !< The other axes.

               rest = tokens
               rest(2)%text = rest(2)%text(1:index(rest(2)%text, 'z') - 1)//rest(2)%text(index(rest(2)%text, 'z') + 1:)
               if (.not. axes_argument(rest, axes, iostat, iomsg)) return
            endblock
            call self%figure%unset_logscale(axes)
            return
         endif
      else
         self%figure%panels(self%figure%current)%zaxis%log = .false.
      endif
      if (.not. axes_argument(tokens, axes, iostat, iomsg)) return
      call self%figure%unset_logscale(axes)
      return
   elseif (keyword(option, 'pointsize', 3_I4P)) then
      self%figure%panels(self%figure%current)%point_scale = 1.0_R8P
      return
   elseif (keyword(option, 'timestamp', 5_I4P)) then
      self%figure%panels(self%figure%current)%stamp = .false.
      return
   elseif (keyword(option, 'mapping', 3_I4P)) then
      self%mapping = 0_I4P
      return
   elseif (keyword(option, 'hidden3d', 3_I4P)) then
      self%figure%panels(self%figure%current)%view3d%hidden3d = .false.
      return
   elseif (option == 'cornerpoles') then
      ! gnuplot 6.0's unset cornerpoles: no vertical from the base plane to the surface's corners
      if (.not. no_more(tokens, 2_I4P, iostat, iomsg)) return
      self%figure%panels(self%figure%current)%view3d%cornerpoles = .false.
      return
   elseif (keyword(option, 'parametric', 3_I4P)) then
      ! gnuplot's unset parametric: the dummy variables back to x and y
      if (self%parametric) then
         self%dummy = ''
         self%dummies = ''
      endif
      self%parametric = .false.
      return
   elseif (keyword(option, 'jitter', 3_I4P)) then
      self%figure%panels(self%figure%current)%jitter_spread = 0.0_R8P
      return
   elseif (keyword(option, 'clip', 2_I4P)) then
      ! gnuplot `unset clip [points|one|two|radial]`: bare, points, one and two
      if (.not. clip_words(self%figure%panels(self%figure%current), tokens, .false., iostat, iomsg)) return
      return
   elseif (option == 'offset' .or. option == 'offsets') then
      self%figure%panels(self%figure%current)%xaxis%offset = 0.0_R8P
      self%figure%panels(self%figure%current)%yaxis%offset = 0.0_R8P
      return
   elseif (keyword(option, 'style', 2_I4P)) then
      ok = .false.
      if (size(tokens) == 2) ok = keyword(tokens(2)%text, 'function', 1_I4P) .or. keyword(tokens(2)%text, 'arrow', 3_I4P) &
                                  .or. keyword(tokens(2)%text, 'fill', 2_I4P)
      if (.not. ok) then
         call fail('unset style: only "function", "arrow" and "fill" are supported', iostat, iomsg)
         return
      endif
      if (keyword(tokens(2)%text, 'fill', 2_I4P)) then
         ! gnuplot's default fill: empty, bordered
         self%figure%panels(self%figure%current)%fill_default = style_object()
      elseif (keyword(tokens(2)%text, 'arrow', 3_I4P)) then
         if (allocated(self%arrow_styles)) deallocate(self%arrow_styles)
         allocate(self%arrow_styles(0))
      else
         self%function_style = 'lines'
      endif
      return
   elseif (keyword(option, 'datafile', 5_I4P)) then
      ! all the datafile settings, or one of them
      if (size(tokens) > 1) then
         if (keyword(tokens(2)%text, 'separator', 3_I4P)) then
            self%separator = ''
         elseif (keyword(tokens(2)%text, 'missing', 3_I4P)) then
            self%missing = ''
         elseif (keyword(tokens(2)%text, 'commentschars', 3_I4P)) then
            self%comments = '#'
         elseif (keyword(tokens(2)%text, 'columnheaders', 7_I4P)) then
            self%column_headers = .false.
         elseif (tokens(2)%text == 'markdown') then
            self%datafile_markdown = .false.
         else
            call fail('unset datafile: unsupported option "'//tokens(2)%text//'" (separator, missing, '// &
                      'commentschars, columnheaders and markdown are)', iostat, iomsg)
            return
         endif
         if (.not. no_more(tokens, 3_I4P, iostat, iomsg)) return
         return
      endif
      self%separator = ''
      self%missing = ''
      self%comments = '#'
      self%column_headers = .false.
      self%datafile_markdown = .false.
      return
   endif
   ! labels, arrows, objects take a tag (handled below)
   if (.not. (keyword(option, 'label', 3_I4P) .or. keyword(option, 'arrow', 3_I4P) .or. &
              keyword(option, 'object', 3_I4P) .or. option == 'link' .or. keyword(option, 'nonlinear', 4_I4P) .or. &
              option == 'pixmap')) then
      ! `unset polar grid` (gnuplot's grid settings)
      if (keyword(option, 'polar', 3_I4P) .and. size(tokens) == 2) then
         if (tokens(2)%text /= 'grid') then
            if (.not. no_more(tokens, 2_I4P, iostat, iomsg)) return
         endif
      elseif (.not. no_more(tokens, 2_I4P, iostat, iomsg)) then
         return
      endif
   endif
   if (keyword(option, 'multiplot', 5_I4P)) then
      if (self%multiplot .and. self%output == '-') then
         call save_output(self, iostat, iomsg)
         if (iostat /= 0_I4P) return
      endif
      call self%figure%unset_multiplot
      ! the origin and size set before a layout, back
      if (self%layout_kept) then
         self%figure%panels(self%figure%current)%origin = self%kept_origin
         self%figure%panels(self%figure%current)%size = self%kept_size
         self%layout_kept = .false.
      endif
      self%multiplot = .false.
      self%advance_pending = .false.
   elseif (keyword(option, 'title', 3_I4P)) then
      call self%figure%set_title('')
   elseif (option == 'caption') then
      call self%figure%set_caption('')
   elseif (keyword(option, 'xlabel', 2_I4P)) then
      call self%figure%set_xlabel('')
   elseif (keyword(option, 'ylabel', 2_I4P)) then
      call self%figure%set_ylabel('')
   elseif (keyword(option, 'y2label', 3_I4P)) then
      call self%figure%set_y2label('')
   elseif (keyword(option, 'x2label', 3_I4P)) then
      call self%figure%set_x2label('')
   elseif (keyword(option, 'rlabel', 3_I4P)) then
      self%figure%panels(self%figure%current)%raxis%label = ''
   elseif (option == 'isotropic') then
      call self%figure%set_size(ratio=0.0_R8P)
   elseif (keyword(option, 'grid', 2_I4P)) then
      call self%figure%set_grid(.false., polar=0.0_R8P)
   elseif (keyword(option, 'polar', 3_I4P)) then
      ! gnuplot: the angular clipping of the grid restored; `unset polar grid` the grid settings too
      self%polar_grid%tmin = 0.0_R8P
      self%polar_grid%tmax = 360.0_R8P
      if (size(tokens) >= 2) then
         if (tokens(2)%text == 'grid') self%polar_grid = polar_grid_type()
      endif
      ! gnuplot's unset polar clears the theta ticks too (unset_tics on its theta axis)
      call self%figure%set_ttics(on=.false.)
      call self%figure%set_polar(.false.)
   elseif (option == 'rgbmax') then
      self%rgbmax = 255.0_R8P
   elseif (keyword(option, 'spiderplot', 3_I4P)) then
      call self%figure%set_spiderplot(.false.)
      if (self%data_style == 'spiderplot') self%data_style = 'lines'
   elseif (option == 'link') then
      ! gnuplot `unset link [x2|y2]`: both, or the one named
      associate(panel => self%figure%panels(self%figure%current))
         if (size(tokens) < 2) then
            panel%link_x2 = .false.
            panel%link_y2 = .false.
         elseif (is_word(tokens(2)%text, 'x x2')) then
            panel%link_x2 = .false.
         elseif (is_word(tokens(2)%text, 'y y2')) then
            panel%link_y2 = .false.
         else
            call fail('unset link: x2 or y2 expected', iostat, iomsg)
            return
         endif
      endassociate
   elseif (keyword(option, 'output', 2_I4P)) then
      ! as a bare `set output`: back to the default output
      if (allocated(self%default_output)) self%output = self%default_output
      self%output_set = .false.
   elseif (keyword(option, 'nonlinear', 4_I4P)) then
      ! gnuplot `unset nonlinear [x|y]`
      associate(panel => self%figure%panels(self%figure%current))
         if (size(tokens) < 2) then
            panel%nonlinear_x = .false.
            panel%nonlinear_y = .false.
         elseif (tokens(2)%text == 'x') then
            panel%nonlinear_x = .false.
         elseif (tokens(2)%text == 'y') then
            panel%nonlinear_y = .false.
         else
            call fail('unset nonlinear: x or y expected (x2, y2, cb and r are not supported)', iostat, iomsg)
            return
         endif
      endassociate
   elseif (option == 'theta') then
      call self%figure%set_theta('right', .false.)
   elseif (keyword(option, 'raxis', 3_I4P)) then
      call self%figure%set_raxis(.false.)
   elseif (keyword(option, 'rtics', 3_I4P)) then
      call self%figure%set_rtics(on=.false.)
   elseif (keyword(option, 'ttics', 3_I4P)) then
      call self%figure%set_ttics(on=.false.)
   elseif (keyword(option, 'border', 3_I4P)) then
      call self%figure%set_border(0_I4P, .false.)
   elseif (keyword(option, 'key', 1_I4P)) then
      call self%figure%set_key(.false.)
   elseif (option == 'readout') then
      call self%figure%set_readout(.false.)
   elseif (keyword(option, 'colorbox', 4_I4P)) then
      call self%figure%set_colorbox(.false.)
   elseif (keyword(option, 'cblabel', 3_I4P)) then
      call self%figure%set_cblabel('')
   elseif (keyword(option, 'boxwidth', 3_I4P)) then
      call self%figure%set_boxwidth()
   elseif (option == 'pixmap' .or. option == 'pixmaps') then
      ! unset pixmap N, unset pixmaps
      block
         integer(I4P) :: n !< Tag.
         integer(I4P) :: j !< Token counter.

         if (size(tokens) > 2 .or. (option == 'pixmap' .and. size(tokens) /= 2) .or. &
             (option == 'pixmaps' .and. size(tokens) /= 1)) then
            call fail('unset pixmap N, or unset pixmaps, expected', iostat, iomsg)
            return
         endif
         if (option == 'pixmap') then
            j = 1_I4P
            if (.not. next_integer(tokens, j, n, iostat, iomsg, self%symbols, host=self)) return
            call self%figure%unset_pixmap(n)
         else
            call self%figure%unset_pixmap()
         endif
      endblock
   elseif (keyword(option, 'label', 3_I4P) .or. keyword(option, 'arrow', 3_I4P) .or. keyword(option, 'object', 3_I4P)) &
      then
      ! unset label|arrow|object [N]
      block
         integer(I4P) :: n !< Tag.
         integer(I4P) :: j !< Token counter.

         if (size(tokens) > 2) then
            call fail('unset '//option//': a tag or nothing expected', iostat, iomsg)
            return
         endif
         if (size(tokens) == 2) then
            j = 1_I4P
            if (.not. next_integer(tokens, j, n, iostat, iomsg, self%symbols, host=self)) return
         endif
         if (keyword(option, 'label', 3_I4P)) then
            if (size(tokens) == 2) then
               call self%figure%unset_label(n)
            else
               call self%figure%unset_label()
            endif
         elseif (keyword(option, 'arrow', 3_I4P)) then
            if (size(tokens) == 2) then
               call self%figure%unset_arrow(n)
            else
               call self%figure%unset_arrow()
            endif
         else
            if (size(tokens) == 2) then
               call self%figure%unset_object(n)
            else
               call self%figure%unset_object()
            endif
         endif
      endblock
   elseif (is_word(option, 'xdata ydata y2data x2data xda yda y2da x2da xdat ydat y2dat x2dat')) then
      call set_time_data(self, option, .false.)
   elseif (keyword(option, 'timefmt', 5_I4P)) then
      self%timefmt = '%d/%m/%y,%H:%M'
      self%symbols%timefmt = self%timefmt
      call self%figure%set_timefmt(self%timefmt)
   elseif (keyword(option, 'xrange', 2_I4P)) then
      call self%figure%set_xrange()
   elseif (keyword(option, 'yrange', 2_I4P)) then
      call self%figure%set_yrange()
   elseif (keyword(option, 'y2range', 3_I4P)) then
      call self%figure%set_y2range()
   elseif (keyword(option, 'x2range', 3_I4P)) then
      call self%figure%set_x2range()
   elseif (keyword(option, 'trange', 2_I4P)) then
      self%figure%panels(self%figure%current)%taxis%min_fixed = .false.
      self%figure%panels(self%figure%current)%taxis%max_fixed = .false.
   elseif (keyword(option, 'rrange', 2_I4P)) then
      self%figure%panels(self%figure%current)%raxis%min_fixed = .false.
      self%figure%panels(self%figure%current)%raxis%max_fixed = .false.
   elseif (keyword(option, 'cbrange', 3_I4P)) then
      ! autoscaled again, as gnuplot
      self%figure%panels(self%figure%current)%cbaxis%min_fixed = .false.
      self%figure%panels(self%figure%current)%cbaxis%max_fixed = .false.
   elseif (keyword(option, 'urange', 2_I4P) .or. keyword(option, 'vrange', 2_I4P)) then
      if (option(1:1) == 'u') self%uv_range(:, 1) = [-5.0_R8P, 5.0_R8P]
      if (option(1:1) == 'v') self%uv_range(:, 2) = [-5.0_R8P, 5.0_R8P]
   elseif (keyword(option, 'autoscale', 4_I4P)) then
      ! gnuplot `unset autoscale [AXES]`: the ranges of the axes (all by default) fixed as they are now
      block
         character(len=:), allocatable :: names !< Axes named.

         names = 'x y x2 y2 z cb'
         if (size(tokens) > 1) names = tokens(2)%text
         associate(panel => self%figure%panels(self%figure%current))
            if (names == 'x y x2 y2 z cb' .or. index(names, 'x') > 0) call fix_range(panel%xaxis)
            if (names == 'x y x2 y2 z cb' .or. index(names, 'y') > 0) call fix_range(panel%yaxis)
            if (names == 'x y x2 y2 z cb') then
               call fix_range(panel%x2axis)
               call fix_range(panel%y2axis)
               call fix_range(panel%zaxis)
               call fix_range(panel%cbaxis)
            elseif (index(names, 'z') > 0) then
               call fix_range(panel%zaxis)
            elseif (index(names, 'cb') > 0) then
               call fix_range(panel%cbaxis)
            endif
         endassociate
      endblock
   elseif (keyword(option, 'dgrid3d', 2_I4P)) then
      self%figure%panels(self%figure%current)%dgrid3d%on = .false.
   elseif (keyword(option, 'contours', 3_I4P)) then
      self%figure%panels(self%figure%current)%contour%on = .false.
   elseif (option == 'clabel') then
      ! gnuplot's deprecated `unset clabel`: all the levels in the surface's color, one key entry (`onecolor`)
      self%figure%panels(self%figure%current)%contour%onecolor = .true.
   elseif (keyword(option, 'pm3d', 2_I4P)) then
      ! the surfaces no more drawn with pm3d (gnuplot: explicit), the pm3d data and function styles back to the defaults
      ! (lines, foresight's data style)
      self%figure%panels(self%figure%current)%pm3d%implicit = .false.
      if (self%data_style == 'pm3d') self%data_style = 'lines'
      if (self%function_style == 'pm3d') self%function_style = 'lines'
   elseif (keyword(option, 'zrange', 2_I4P)) then
      self%figure%panels(self%figure%current)%zaxis%min_fixed = .false.
      self%figure%panels(self%figure%current)%zaxis%max_fixed = .false.
   elseif (keyword(option, 'zlabel', 2_I4P)) then
      self%figure%panels(self%figure%current)%zaxis%label = ''
   elseif (keyword(option, 'ztics', 3_I4P)) then
      call self%figure%panels(self%figure%current)%zaxis%tics%disable
   elseif (keyword(option, 'mztics', 3_I4P)) then
      self%figure%panels(self%figure%current)%zaxis%tics%minor = 0_I4P
   elseif (keyword(option, 'zzeroaxis', 5_I4P)) then
      self%figure%panels(self%figure%current)%view3d%zzeroaxis = .false.
   elseif (keyword(option, 'surface', 2_I4P)) then
      self%figure%panels(self%figure%current)%view3d%surface = .false.
   elseif (keyword(option, 'view', 2_I4P)) then
      ! gnuplot 6.0: unset view is set view 60, 30, 1, 1 (the map off)
      block
         type(view3d_object) :: fresh !< Default view.

         self%figure%panels(self%figure%current)%view3d%rot_x = fresh%rot_x
         self%figure%panels(self%figure%current)%view3d%rot_z = fresh%rot_z
         self%figure%panels(self%figure%current)%view3d%scale = fresh%scale
         self%figure%panels(self%figure%current)%view3d%zscale = fresh%zscale
         self%figure%panels(self%figure%current)%view3d%map = fresh%map
      endblock
   elseif (is_word(option, 'lmargin rmargin tmargin bmargin lmar rmar tmar bmar lmarg rmarg tmarg bmarg')) then
      call self%figure%set_margin(option(1:1))
   elseif (keyword(option, 'margins', 4_I4P)) then
      call self%figure%set_margin('l')
      call self%figure%set_margin('r')
      call self%figure%set_margin('t')
      call self%figure%set_margin('b')
   elseif (keyword(option, 'zeroaxis', 4_I4P)) then
      call self%figure%set_zeroaxis('x y x2 y2', on=.false.)
   elseif (keyword(option, 'xzeroaxis', 5_I4P)) then
      call self%figure%set_zeroaxis('x', on=.false.)
   elseif (keyword(option, 'yzeroaxis', 5_I4P)) then
      call self%figure%set_zeroaxis('y', on=.false.)
   elseif (keyword(option, 'x2zeroaxis', 6_I4P)) then
      call self%figure%set_zeroaxis('x2', on=.false.)
   elseif (keyword(option, 'y2zeroaxis', 6_I4P)) then
      call self%figure%set_zeroaxis('y2', on=.false.)
   elseif (keyword(option, 'tics', 3_I4P)) then
      ! every axis, as gnuplot
      call self%figure%unset_xtics
      call self%figure%unset_ytics
      call self%figure%unset_x2tics
      call self%figure%unset_y2tics
      call self%figure%unset_cbtics
      call self%figure%panels(self%figure%current)%zaxis%tics%disable
   elseif (keyword(option, 'xtics', 3_I4P)) then
      call self%figure%unset_xtics
   elseif (keyword(option, 'ytics', 3_I4P)) then
      call self%figure%unset_ytics
   elseif (keyword(option, 'y2tics', 4_I4P)) then
      call self%figure%unset_y2tics
   elseif (keyword(option, 'x2tics', 4_I4P)) then
      call self%figure%unset_x2tics
   elseif (keyword(option, 'cbtics', 4_I4P)) then
      call self%figure%unset_cbtics
   elseif (keyword(option, 'mxtics', 3_I4P)) then
      call self%figure%set_mxtics(0_I4P)
   elseif (keyword(option, 'mytics', 3_I4P)) then
      call self%figure%set_mytics(0_I4P)
   elseif (keyword(option, 'my2tics', 4_I4P)) then
      call self%figure%set_my2tics(0_I4P)
   elseif (keyword(option, 'mx2tics', 4_I4P)) then
      call self%figure%set_mx2tics(0_I4P)
   elseif (keyword(option, 'mcbtics', 4_I4P)) then
      call self%figure%set_mcbtics(0_I4P)
   elseif (keyword(option, 'format', 3_I4P)) then
      call self%figure%set_format('')
   elseif (keyword(option, 'print', 2_I4P)) then
      self%print_file = ''
   elseif (keyword(option, 'table', 3_I4P)) then
      self%table = .false.
   elseif (keyword(option, 'errorbars', 6_I4P) .or. keyword(option, 'bars', 3_I4P)) then
      ! no crossbars, as gnuplot's unset errorbars
      self%figure%panels(self%figure%current)%errorbar_size = 0.0_R8P
   elseif (keyword(option, 'samples', 3_I4P)) then
      self%samples = 100_I4P
      self%samples2 = 100_I4P
   elseif (keyword(option, 'isosamples', 3_I4P)) then
      self%isosamples = 10_I4P
      self%isosamples1 = 10_I4P
   elseif (keyword(option, 'mouse', 3_I4P) .or. &
           keyword(option, 'macros', 3_I4P)) then
      ! surfaces, interactive terminals, macros always on: nothing to undo
      continue
   elseif (keyword(option, 'minussign', 5_I4P) .or. keyword(option, 'minus_sign', 5_I4P)) then
      self%minus_sign = .false.
   elseif (keyword(option, 'micro', 3_I4P)) then
      self%micro = .false.
   elseif (keyword(option, 'overflow', 3_I4P)) then
      ! `+` and `-` wrap around as two's complement, gnuplot's `unset overflow`
      self%overflow_mode = OVERFLOW_IGNORE
   elseif (keyword(option, 'mttics', 3_I4P)) then
      self%figure%panels(self%figure%current)%ttics%minor = MINOR_NONE
   elseif (keyword(option, 'walls', 4_I4P)) then
      ! every grid wall off
      self%figure%panels(self%figure%current)%wall_on = .false.
   elseif (option == 'boxdepth') then
      self%figure%panels(self%figure%current)%boxdepth = 0.0_R8P
   elseif (option == 'contourfill') then
      ! gnuplot's unset_contourfill: auto 5, the palette
      self%figure%panels(self%figure%current)%cfill_mode = 0_I4P
      self%figure%panels(self%figure%current)%cfill_n = 5_I4P
      self%figure%panels(self%figure%current)%cfill_lt = -1_I4P
   else
      call fail('unsupported option "unset '//option//'"', iostat, iomsg)
   endif
   endsubroutine script_unset_command

   ! helpers
endmodule foresight_script_unset
