!< foresight_script_util, shared parsing, token, style, expression and data utilities.
module foresight_script_util
!< foresight_script_util, shared parsing, token, style, expression and data utilities.
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite, ieee_is_nan, ieee_quiet_nan, ieee_value
use, intrinsic :: iso_fortran_env, only : error_unit, input_unit, output_unit
use foresight_axes, only : axes_names, axes_object, contour_label, surface_contours, &
                           MAX_LINETYPES, boxplot_style, boxplot_words, polar_series, &
                           spider_words, POLAR_STYLES, colormap_object
use foresight_datafile, only : datafile_object
use foresight_fingerprint, only : file_fingerprint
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

implicit none
private
public :: hit_text
public :: gnuplot_values
public :: string_expression
public :: font_spec
public :: string_argument
public :: text_color
public :: for_clauses
public :: for_values
public :: set_loop_variable
public :: truth_of
public :: word_count
public :: first_word
public :: set_parameter
public :: get_parameter
public :: has_mesh
public :: is_mesh
public :: is_for
public :: push_comma
public :: register_run
public :: mesh_warning
public :: array_elements
public :: real_text
public :: expand_macros
public :: range_value
public :: set_time_data
public :: load_data
public :: register_file
public :: save_output
public :: plot_ranges
public :: is_cntrparam_word
public :: fix_range
public :: latex_title
public :: item_auto_title
public :: sector_values
public :: exact_real
public :: axis_span
public :: smooth_scans3d
public :: map_points
public :: set_heights
public :: append_text
public :: using_parts
public :: replace_colons
public :: top_colon
public :: is_datablock
public :: string_variable_of
public :: push_local
public :: last_semicolon
public :: heredoc
public :: for_follows
public :: leading_word
public :: inline_name
public :: inline_items
public :: inline_statement
public :: matching
public :: block_body
public :: autoscale_axis
public :: old_if
public :: same_line_end
public :: parenthesized
public :: mentions
public :: split_words
public :: split_range
public :: default_styles
public :: expand_backquotes
public :: closing_bracket
public :: split_arguments
public :: after_command
public :: axes_argument
public :: style_code
public :: smooth_name
public :: canonical_style
public :: change_extension
public :: extension
public :: is_multiplot_option
public :: resolve_colors
public :: coordinate_system
public :: next_integer
public :: clip_words
public :: next_real
public :: next_length
public :: next_word
public :: no_more
public :: split_using
public :: parse_using
public :: apply_line_style
public :: columnhead_title
public :: function_drawable
public :: colormap_index
public :: plain_data_format
public :: findloc_name
public :: in_wedge
public :: is_item_option
public :: is_line_option
public :: special_color
public :: argb_color
public :: line_option
public :: matrix_every
public :: parse_every
public :: first_columns
public :: plain_columns
public :: sum_head
public :: expression_end
public :: expression_source
public :: valid_axes
public :: sharpened
public :: above_below_base
public :: filled_options
public :: read_whole
public :: to_number
public :: vgrid_index
public :: vgrid_ranges
public :: split_top
public :: voxel_word

integer, parameter :: DATA_CACHE_SIZE = 8 !< Data files kept parsed (`cached_load`).
type :: data_cache_entry
   !< A data file as `load_data` parsed it: the file, the options of the read, the file's fingerprint then, the data.
   character(len=:), allocatable :: file          !< File name.
   character(len=:), allocatable :: separator     !< `set datafile separator`.
   character(len=:), allocatable :: missing       !< `set datafile missing`.
   character(len=:), allocatable :: comments      !< `set datafile commentschars`.
   logical                       :: keep_text = .false. !< Cell texts kept.
   logical                       :: markdown = .false.  !< Read as Markdown tables.
   integer(I4P)                  :: skip = -1_I4P !< First lines not read (-1: absent).
   integer(I8P)                  :: fp(2) = [-1_I8P, 0_I8P] !< The file's size and content hash when parsed.
   integer(I8P)                  :: used = 0_I8P  !< When it was last used (`data_cache_clock`).
   type(datafile_object)         :: data          !< The data parsed.
endtype data_cache_entry
type(data_cache_entry), save :: data_cache(DATA_CACHE_SIZE) !< Data files parsed, reused while unchanged: a plot of six
                                                            !< columns of one file reads it once, and a script run again
                                                            !< on unchanged files reads none (szaghi/figure#17 G2).
integer(I8P), save           :: data_cache_clock = 0_I8P   !< Uses counted, for the least recently used entry.

contains
   subroutine gnuplot_values(self)
   !< gnuplot's GPVAL_* variables of foresight: the gnuplot version it follows (6.0, patchlevel 0), its compile options
   !< (only those of gnuplot that foresight has: scripts test them to skip what is missing), the encoding, the
   !< terminal and the terminals, the system.
   class(script_state), intent(inout) :: self    !< Interpreter.
   character(len=:), allocatable       :: text    !< Command output.
   integer(I4P)                        :: status  !< Command status.

   call self%symbols%set_value('GPVAL_VERSION', 6.0_R8P, is_int=.false.)
   call self%symbols%set_string('GPVAL_PATCHLEVEL', '0')
   call self%symbols%set_string('GPVAL_COMPILE_OPTIONS', '+OBJECTS +STATS +POLARGRID +FUNCTIONBLOCKS '// &
                                '+CHI_SHAPES +LIBCERF +COMPLEX_FUNCS +WATCHPOINTS +GD_PNG -EXTERNAL_FUNCTIONS')
   call self%symbols%set_string('GPVAL_ENCODING', self%encoding)
   call self%symbols%set_string('GPVAL_TERM', self%term_name)
   call self%symbols%set_string('GPVAL_TERMINALS', 'block cairolatex dumb html pdf pdfcairo svg unknown')
   call self%symbols%set_string('GPVAL_DEGREE_SIGN', achar(194)//achar(176))
   ! gnuplot's reserved voxel variables (scripts test exists("VoxelDistance") for voxel support)
   call self%symbols%set_value('VoxelDistance', 0.0_R8P, is_int=.false.)
   call self%symbols%set_value('GridDistance', 0.0_R8P, is_int=.false.)
   call command_output('uname -s', text, status)
   if (status /= 0_I4P .or. len(text) == 0) text = 'unknown'
   if (text(len(text):len(text)) == new_line('a')) text = text(1:len(text) - 1)
   call self%symbols%set_string('GPVAL_SYSNAME', text)
   call command_output('uname -m', text, status)
   if (status /= 0_I4P .or. len(text) == 0) text = 'unknown'
   if (text(len(text):len(text)) == new_line('a')) text = text(1:len(text) - 1)
   call self%symbols%set_string('GPVAL_MACHINE', text)
   endsubroutine gnuplot_values


   function string_expression(self, tokens, i, text, iostat, iomsg) result(ok)
   !< The string expression starting at token `i`, as gnuplot takes one wherever a string goes: a quoted string, or
   !< an expression of strings, string variables and functions (`"run".i.".dat"`, `sprintf("p = %.2f", p)`, `name`). On
   !< return `i` is its last token. A number is an error.
   class(script_state),          intent(inout) :: self      !< Interpreter.
   type(token_object),            intent(in)    :: tokens(:) !< Tokens.
   integer(I4P),                  intent(inout) :: i         !< First token in, last token out.
   character(len=:), allocatable, intent(out)   :: text      !< String.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   logical                                      :: ok        !< Success.
   integer(I4P)                                 :: last      !< Last token.
   logical                                      :: is_string !< A string value.

   iostat = 0_I4P
   iomsg = ''
   text = ''
   ok = .false.
   last = expression_end(tokens, i)
   if (last == i .and. tokens(i)%kind == TOKEN_STRING) then
      text = tokens(i)%text
      ok = .true.
      return
   endif
   ! a datablock name stands for its data, as a file name
   if (last == i .and. tokens(i)%kind == TOKEN_WORD) then
      if (is_datablock(tokens(i)%text) .or. self%symbols%is_array(tokens(i)%text)) then
         text = tokens(i)%text
         ok = .true.
         return
      endif
   endif
   call self%symbols%text_of(expression_source(tokens(i:last)), text, is_string, iostat, iomsg, &
                             degrees=self%figure%panels(self%figure%current)%degrees, host=self)
   if (iostat /= 0_I4P) return
   if (.not. is_string) then
      call fail('a string is expected, found the number '//text, iostat, iomsg)
      return
   endif
   i = last
   ok = .true.
   endfunction string_expression


   function string_argument(self, tokens, text, iostat, iomsg) result(ok)
   !< Optional string expression after an option (`set title "T"`, `set output name . ".svg"`); absent means empty.
   class(script_state),          intent(inout) :: self      !< Interpreter.
   type(token_object),            intent(in)  :: tokens(:) !< Option tokens.
   character(len=:), allocatable, intent(out) :: text      !< String.
   integer(I4P),                  intent(out) :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out) :: iomsg     !< Error message.
   logical                                    :: ok        !< Success.
   integer(I4P)                               :: i         !< Last token of the string.

   iostat = 0_I4P
   iomsg = ''
   text = ''
   ok = .true.
   if (size(tokens) < 2) return
   i = 2_I4P
   ok = string_expression(self, tokens, i, text, iostat, iomsg)
   if (.not. ok) then
      iomsg = 'set '//tokens(1)%text//': '//iomsg
      return
   endif
   if (i < size(tokens, kind=I4P)) then
      call fail('set '//tokens(1)%text//': unexpected "'//tokens(i + 1_I4P)%text//'" after the string', iostat, iomsg)
      ok = .false.
   endif
   endfunction string_argument


   function text_color(self, tokens, i, color, iostat, iomsg) result(ok)
   !< `tc|textcolor COLOR` with `tc` at token `i`, left on the color's last token: `lt N` (linetype N's color), else as
   !< a line color (`rgb "red"`, `"#rrggbb"`, a number); palette colors refused.
   class(script_state),          intent(inout) :: self      !< Interpreter.
   type(token_object),            intent(in)    :: tokens(:) !< Statement tokens.
   integer(I4P),                  intent(inout) :: i         !< Token counter.
   character(len=*),              intent(inout) :: color     !< Color read.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   logical                                      :: ok        !< Read.
   type(token_object), allocatable              :: copy(:)   !< Tokens, `lc` for the color word.
   type(line_style_object)                      :: probe     !< Color read.

   iostat = 0_I4P
   iomsg = ''
   ! `tc def[ault]`: the default text color (gnuplot's TC_DEFAULT)
   if (i < size(tokens, kind=I4P)) then
      if (tokens(i + 1_I4P)%kind == TOKEN_WORD .and. keyword(tokens(i + 1_I4P)%text, 'default', 3_I4P)) then
         i = i + 1_I4P
         color = ''
         ok = .true.
         return
      endif
   endif
   ! `tc lt N`: the color of linetype N
   if (i < size(tokens, kind=I4P)) then
      if (tokens(i + 1_I4P)%text == 'lt' .or. keyword(tokens(i + 1_I4P)%text, 'linetype', 5_I4P)) then
         block
            integer(I4P) :: n !< Linetype.

            i = i + 1_I4P
            ok = next_integer(tokens, i, n, iostat, iomsg, self%symbols, host=self)
            if (.not. ok) return
            color = default_color(max(n, 1_I4P), self%figure%panels(self%figure%current)%linecolors)
         endblock
         return
      endif
   endif
   copy = tokens
   copy(i)%text = 'lc'
   ok = line_option(copy, i, probe, iostat, iomsg, self%figure%panels(self%figure%current)%linecolors, self%symbols, host=self, &
         dash_patterns=self%figure%dashes)
   if (.not. ok) return
   if (allocated(probe%lc)) then
      if (index(probe%lc, '*') == 1) then
         call fail('palette colors do not apply to text', iostat, iomsg)
         ok = .false.
         return
      endif
      color = probe%lc
   endif
   endfunction text_color


   subroutine for_clauses(rest, specs, iostat, iomsg)
   !< The leading `for [...]` clauses of `rest` (brackets removed), `rest` left after them.
   character(len=:), allocatable,   intent(inout) :: rest     !< Text, the clauses removed.
   type(token_object), allocatable, intent(out)   :: specs(:) !< Clauses.
   integer(I4P),                    intent(out)   :: iostat   !< 0 on success.
   character(len=:), allocatable,   intent(out)   :: iomsg    !< Error message.
   type(token_object)                             :: spec     !< One clause.
   integer(I4P)                                   :: close    !< Closing bracket.

   iostat = 0_I4P
   iomsg = ''
   allocate(specs(0))
   do while (leading_word(rest) == 'for')
      rest = trim(adjustl(rest(4:)))
      close = 0_I4P
      if (len(rest) > 0) then
         if (rest(1:1) == '[') close = matching(rest, 1_I4P)
      endif
      if (close == 0_I4P) then
         call fail('for: [i = a:b] or [w in "words"] expected', iostat, iomsg)
         return
      endif
      spec%text = rest(2:close - 1_I4P)
      call push(specs, spec)
      rest = trim(adjustl(rest(close + 1_I4P:)))
   enddo
   endsubroutine for_clauses


   subroutine for_values(self, text, var, values, words, iostat, iomsg)
   !< The values of a `for` clause: `var = a:b[:c]` (integers, bounds truncated, `c` 1 by default) or `var in "w1 w2"`
   !< (the words of a string expression, `words` true).
   class(script_state),            intent(inout) :: self    !< Interpreter.
   character(len=*),                intent(in)  :: text      !< Clause, brackets removed.
   character(len=:), allocatable,   intent(out) :: var       !< Loop variable.
   type(token_object), allocatable, intent(out) :: values(:) !< Values, as text.
   logical,                         intent(out) :: words     !< `in` form: the values are strings.
   integer(I4P),                    intent(out) :: iostat    !< 0 on success.
   character(len=:), allocatable,   intent(out) :: iomsg     !< Error message.
   character(len=:), allocatable :: parts(:)  !< Range ends.
   character(len=:), allocatable :: list      !< `in` words.
   type(token_object)            :: item      !< One value.
   logical                       :: is_string !< A string.
   integer(I8P)                  :: range(3)  !< First, last, step.
   integer(I8P)                  :: v         !< Value.
   integer(I4P)                  :: e         !< `=` or ` in `.
   integer(I4P)                  :: j         !< Counter.
   real(R8P)                     :: x         !< Bound.

   iostat = 0_I4P
   iomsg = ''
   allocate(values(0))
   words = .false.
   e = index(text, ' in ', kind=I4P)
   if (e > 0_I4P .and. (index(text, '=') == 0 .or. index(text, '=') > e)) then
      words = .true.
      var = trim(adjustl(text(1:e - 1_I4P)))
      call self%symbols%text_of(trim(adjustl(text(e + 4_I4P:))), list, is_string, iostat, iomsg, &
                                degrees=self%figure%panels(self%figure%current)%degrees, host=self)
      if (iostat /= 0_I4P) return
      if (.not. is_string) then
         call fail('a string of words is expected after in', iostat, iomsg)
         return
      endif
      call split_words(list, values)
   else
      e = index(text, '=', kind=I4P)
      if (e == 0_I4P) then
         call fail('i = a:b[:c] or w in "words" expected', iostat, iomsg)
         return
      endif
      var = trim(adjustl(text(1:e - 1_I4P)))
      call split_range(text(e + 1_I4P:), parts)
      if (size(parts) < 2 .or. size(parts) > 3) then
         call fail('i = a:b[:c] expected', iostat, iomsg)
         return
      endif
      range = [1_I8P, 0_I8P, 1_I8P]
      do j = 1_I4P, size(parts, kind=I4P)
         if (trim(adjustl(parts(j))) == '*') then
            call fail('unbounded iteration is not accepted', iostat, iomsg)
            return
         endif
         call self%symbols%constant(trim(parts(j)), x, iostat, iomsg, &
                                    degrees=self%figure%panels(self%figure%current)%degrees, host=self)
         if (iostat /= 0_I4P) return
         if (abs(x) >= 9.0e18_R8P) then
            call fail('bound out of range', iostat, iomsg)
            return
         endif
         range(j) = int(x, I8P)
      enddo
      if (range(3) == 0_I8P) then
         call fail('the step must not be 0', iostat, iomsg)
         return
      endif
      v = range(1)
      do while ((range(3) > 0_I8P .and. v <= range(2)) .or. (range(3) < 0_I8P .and. v >= range(2)))
         item%text = int_str(v)
         call push(values, item)
         v = v + range(3)
      enddo
   endif
   if (len(var) == 0 .or. verify(var, UNAME_CHARS) > 0) then
      call fail('invalid loop variable "'//var//'"', iostat, iomsg)
   endif
   endsubroutine for_values


   subroutine set_loop_variable(self, name, value, is_string)
   !< Set the loop variable `name` to `value`: a string (a word) or an integer in decimal.
   class(script_state), intent(inout) :: self      !< Interpreter.
   character(len=*),     intent(in)    :: name      !< Variable.
   character(len=*),     intent(in)    :: value     !< Value.
   logical,              intent(in)    :: is_string !< A string.
   integer(I8P)                        :: v         !< Integer value.

   if (is_string) then
      call self%symbols%set_string(name, value)
   else
      read(value, *) v
      call self%symbols%set_value(name, real(v, R8P), .true.)
   endif
   endsubroutine set_loop_variable


   subroutine truth_of(self, condition, holds, iostat, iomsg)
   !< Whether the constant expression `condition` holds (a number other than 0; a string is an error).
   class(script_state),          intent(inout) :: self    !< Interpreter.
   character(len=*),              intent(in)  :: condition !< Condition.
   logical,                       intent(out) :: holds     !< True.
   integer(I4P),                  intent(out) :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out) :: iomsg     !< Error message.
   character(len=:), allocatable              :: text      !< Value.
   logical                                    :: is_string !< A string.
   real(R8P)                                  :: v         !< Value.

   holds = .false.
   call self%symbols%text_of(condition, text, is_string, iostat, iomsg, &
                             degrees=self%figure%panels(self%figure%current)%degrees, host=self)
   if (iostat /= 0_I4P) return
   if (is_string) then
      call fail('a string used as a condition: '//condition, iostat, iomsg)
      return
   endif
   call self%symbols%constant(condition, v, iostat, iomsg, degrees=self%figure%panels(self%figure%current)%degrees, host=self)
   holds = v /= 0.0_R8P
   endsubroutine truth_of


   pure function word_count(text) result(n)
   !< Number of blank separated words of `text`.
   character(len=*), intent(in) :: text !< Text.
   integer(I4P)                 :: n    !< Words.
   integer(I4P)                 :: k    !< Character counter.

   n = 0_I4P
   do k = 1_I4P, len(text, kind=I4P)
      if (text(k:k) == ' ') cycle
      if (k == 1_I4P) then
         n = n + 1_I4P
      elseif (text(k - 1_I4P:k - 1_I4P) == ' ') then
         n = n + 1_I4P
      endif
   enddo
   endfunction word_count


   pure function first_word(text) result(word)
   !< The first blank separated word of `text`.
   character(len=*), intent(in)  :: text !< Text.
   character(len=:), allocatable :: word !< First word.
   integer(I4P)                  :: b    !< Its end.

   word = trim(adjustl(text))
   b = index(word, ' ', kind=I4P)
   if (b > 0_I4P) word = word(1:b - 1_I4P)
   endfunction first_word


   subroutine set_parameter(symbols, name, v)
   !< Set the fit parameter `name` to `v`: a user variable, or an array element `A[i]` (gnuplot's `via A[1], A[2]`).
   type(symbols_object), intent(inout) :: symbols !< Symbols.
   character(len=*),     intent(in)    :: name    !< Parameter.
   real(R8P),            intent(in)    :: v       !< Value.
   integer(I4P)                        :: b       !< Bracket.
   integer(I8P)                        :: k       !< Element.
   integer(I4P)                        :: ios     !< Read status.
   logical                             :: ok      !< Set.
   type(value_object)                  :: e       !< Element value (by components: nvfortran 26.9).

   b = index(name, '[', kind=I4P)
   if (b > 1_I4P .and. name(len(name):len(name)) == ']') then
      read(name(b + 1_I4P:len(name) - 1), *, iostat=ios) k
      e%r = v
      if (ios == 0_I4P) call symbols%set_element(name(1:b - 1_I4P), k, e, ok)
   else
      call symbols%set_value(name, v, .false.)
   endif
   endsubroutine set_parameter


   subroutine get_parameter(symbols, name, v, found)
   !< Value of the fit parameter `name`: a user variable or an array element `A[i]`; `found` false if none (or none
   !< set).
   type(symbols_object), intent(in)  :: symbols !< Symbols.
   character(len=*),     intent(in)  :: name    !< Parameter.
   real(R8P),            intent(out) :: v       !< Value.
   logical,              intent(out) :: found   !< A value found.
   integer(I4P)                      :: b       !< Bracket.
   integer(I8P)                      :: k       !< Element.
   integer(I4P)                      :: ios     !< Read status.
   type(value_object)                :: e       !< Element.
   logical                           :: set     !< Element set.

   v = 0.0_R8P
   found = .false.
   b = index(name, '[', kind=I4P)
   if (b > 1_I4P .and. name(len(name):len(name)) == ']') then
      read(name(b + 1_I4P:len(name) - 1), *, iostat=ios) k
      if (ios /= 0_I4P) return
      call symbols%get_element(name(1:b - 1_I4P), k, e, found, set)
      found = found .and. set .and. .not. e%is_string
      if (found) v = merge(real(e%i, R8P), e%r, e%is_int)
   else
      call symbols%value_of(name, v, found)
   endif
   endsubroutine get_parameter

   ! private procedures

   pure function has_mesh(tokens) result(yes)
   !< Whether an item is a field of a simulation: the word `mesh` after a file, at the start of an item.
   type(token_object), intent(in) :: tokens(:) !< Tokens.
   logical                        :: yes       !< One is.
   integer(I4P)                   :: k         !< Counter.

   yes = .true.
   do k = 2_I4P, size(tokens, kind=I4P)
      if (is_mesh(tokens, k)) return
   enddo
   yes = .false.
   endfunction has_mesh


   pure function is_mesh(tokens, k) result(yes)
   !< Whether the token `k` is the word `mesh` after the file of an item.
   type(token_object), intent(in) :: tokens(:) !< Tokens.
   integer(I4P),       intent(in) :: k         !< Token.
   logical                        :: yes       !< It is.

   yes = .false.
   if (k < 2_I4P) return
   if (tokens(k)%kind /= TOKEN_WORD .or. tokens(k)%text /= 'mesh') return
   if (tokens(k - 1_I4P)%kind == TOKEN_COMMA .or. tokens(k - 1_I4P)%kind == TOKEN_RANGE) return
   yes = k == 2_I4P
   if (yes) return
   yes = tokens(k - 2_I4P)%kind == TOKEN_COMMA .or. tokens(k - 2_I4P)%kind == TOKEN_RANGE
   endfunction is_mesh


   pure function is_for(tokens, k) result(yes)
   !< Whether the tokens `k` and `k + 1` are an iteration, `for [...]`.
   type(token_object), intent(in) :: tokens(:) !< Tokens.
   integer(I4P),       intent(in) :: k         !< Token.
   logical                        :: yes       !< They are.

   yes = .false.
   if (k < 1_I4P .or. k + 1_I4P > size(tokens, kind=I4P)) return
   yes = tokens(k)%kind == TOKEN_WORD .and. tokens(k)%text == 'for' .and. tokens(k + 1_I4P)%kind == TOKEN_RANGE
   endfunction is_for


   subroutine push_comma(items)
   !< Append a comma to tokens.
   type(token_object), allocatable, intent(inout) :: items(:) !< Tokens.
   type(token_object)                             :: t        !< Comma.

   t%kind = TOKEN_COMMA
   t%text = ','
   call push(items, t)
   endsubroutine push_comma


   subroutine register_run(self, run, r)
   !< Remember a run whose newest checkpoint is shown (once): its number `r`.
   class(script_state), intent(inout) :: self     !< Interpreter.
   character(len=*),     intent(in)    :: run      !< Run.
   integer(I4P),         intent(out)   :: r        !< Number.
   type(token_object)                  :: entry    !< New entry.
   integer(I8P), allocatable           :: steps(:) !< Iterations, one more.

   do r = 1_I4P, size(self%mesh_runs, kind=I4P)
      if (self%mesh_runs(r)%text == run) return
   enddo
   entry%text = run
   call push(self%mesh_runs, entry)
   r = size(self%mesh_runs, kind=I4P)
   allocate(steps(r))
   steps(1:r - 1_I4P) = self%mesh_steps
   steps(r) = -1_I8P
   deallocate(self%mesh_steps)
   allocate(self%mesh_steps(r))
   self%mesh_steps = steps
   endsubroutine register_run


   subroutine mesh_warning(self)
   !< Say once that a derivative was taken without the ghosts it needs.
   class(script_state), intent(inout) :: self !< Interpreter.

   if (self%mesh_warned) return
   self%mesh_warned = .true.
   write(error_unit, '(A)') 'foresight: mesh: no ghost layers left for a derivative: one-sided at the faces of the blocks'
   endsubroutine mesh_warning


   subroutine array_elements(self, tokens, text, merged)
   !< The `tokens` of a plot command with each array name followed at once by its brackets (`U[i]`, no blank between)
   !< joined into one word, the element: the tokenizer ends a word at `[`, a range of the plot otherwise.
   class(script_state),            intent(in)  :: self      !< Interpreter.
   type(token_object),              intent(in)  :: tokens(:) !< Tokens.
   character(len=*),                intent(in)  :: text      !< The statement.
   type(token_object), allocatable, intent(out) :: merged(:) !< Tokens, the elements joined.
   integer(I4P)                                 :: k         !< Token counter.
   integer(I4P)                                 :: n         !< Tokens kept.
   logical                                      :: join      !< Join the next token.

   allocate(merged(size(tokens)))
   n = 0_I4P
   k = 1_I4P
   do while (k <= size(tokens, kind=I4P))
      n = n + 1_I4P
      merged(n) = tokens(k)
      join = .false.
      if (k < size(tokens, kind=I4P) .and. tokens(k)%kind == TOKEN_WORD) then
         if (tokens(k + 1_I4P)%kind == TOKEN_RANGE .and. tokens(k + 1_I4P)%first == tokens(k)%last + 1_I4P .and. &
             tokens(k)%last >= tokens(k)%first .and. tokens(k + 1_I4P)%last <= len(text)) &
            join = self%symbols%is_array(tokens(k)%text)
      endif
      if (join) then
         merged(n)%text = text(tokens(k)%first:tokens(k + 1_I4P)%last)
         merged(n)%last = tokens(k + 1_I4P)%last
         k = k + 2_I4P
      else
         k = k + 1_I4P
      endif
   enddo
   ! through a temporary (nvfortran 26.9: no self-assignment of a section)
   block
      type(token_object), allocatable :: kept(:) !< The tokens kept.

      allocate(kept(n))
      if (n > 0_I4P) kept(:) = merged(1:n)
      call move_alloc(kept, merged)
   endblock
   endsubroutine array_elements


   pure function real_text(v) result(text)
   !< `v` written to round trip.
   real(R8P), intent(in)         :: v    !< Value.
   character(len=:), allocatable :: text !< Text.
   character(len=32)             :: cell !< Buffer.

   write(cell, '(ES24.16E3)') v
   text = trim(adjustl(cell))
   endfunction real_text


   subroutine expand_macros(self, statement, expanded, iostat, iomsg)
   !< gnuplot macros: each `@name` outside quotes replaced by the value of the string variable `name`.
   class(script_state),          intent(in)  :: self      !< Interpreter.
   character(len=*),              intent(in)  :: statement !< Statement.
   character(len=:), allocatable, intent(out) :: expanded  !< Statement after substitution.
   integer(I4P),                  intent(out) :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out) :: iomsg     !< Error message.
   character(len=*), parameter    :: LETTERS = UNAME_START !< Name start.
   character(len=:), allocatable  :: value     !< Variable value.
   character(len=1)               :: quote     !< Open quote, blank if none.
   integer(I4P)                   :: i         !< Character counter.
   integer(I4P)                   :: e         !< Name end.
   logical                        :: found     !< String variable found.

   iostat = 0_I4P
   iomsg = ''
   expanded = ''
   if (index(statement, '@') == 0) then
      expanded = statement
      return
   endif
   quote = ' '
   i = 1_I4P
   do while (i <= len(statement, kind=I4P))
      associate(c => statement(i:i))
         if (quote /= ' ') then
            if (c == quote) quote = ' '
            if (c == '\' .and. quote == '"' .and. i < len(statement)) then
               expanded = expanded//statement(i:i + 1_I4P)
               i = i + 2_I4P
               cycle
            endif
         elseif (c == '"' .or. c == "'") then
            quote = c
         elseif (c == '#') then
            ! a comment: left as it is
            expanded = expanded//statement(i:)
            return
         elseif (c == '@' .and. i < len(statement)) then
            if (scan(statement(i + 1_I4P:i + 1_I4P), LETTERS) > 0) then
               e = verify(statement(i + 1_I4P:), UNAME_CHARS, kind=I4P)
               if (e == 0_I4P) then
                  e = len(statement, kind=I4P)
               else
                  e = i + e - 1_I4P
               endif
               call self%symbols%string_of(statement(i + 1_I4P:e), value, found)
               if (.not. found) then
                  call fail('macro @'//statement(i + 1_I4P:e)//': no string variable '//statement(i + 1_I4P:e), &
                            iostat, iomsg)
                  return
               endif
               expanded = expanded//value
               i = e + 1_I4P
               cycle
            endif
         endif
         expanded = expanded//c
      endassociate
      i = i + 1_I4P
   enddo
   endsubroutine expand_macros


   subroutine range_value(self, text, v, iostat, iomsg)
   !< Value of a range end: a number, a constant expression (`2*pi`, user variables), or a string: a time read with the
   !< timefmt (`set xrange ["2024-03-01":"2024-03-02"]` on a time axis).
   class(script_state),          intent(inout) :: self    !< Interpreter.
   character(len=*),              intent(in)  :: text      !< End text.
   real(R8P),                     intent(out) :: v         !< Value.
   integer(I4P),                  intent(out) :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out) :: iomsg     !< Error message.
   character(len=:), allocatable              :: value     !< Value as text.
   logical                                    :: is_string !< A string value.
   logical                                    :: ok        !< Time read.

   iostat = 0_I4P
   iomsg = ''
   if (to_number(text, v)) return
   call self%symbols%text_of(text, value, is_string, iostat, iomsg, &
                             degrees=self%figure%panels(self%figure%current)%degrees, host=self)
   if (iostat /= 0_I4P) return
   if (is_string) then
      call strptime(self%timefmt, value, v, ok)
      if (.not. ok) call fail('the time "'//value//'" does not match the timefmt "'//self%timefmt//'"', iostat, iomsg)
      return
   endif
   call self%symbols%constant(text, v, iostat, iomsg, degrees=self%figure%panels(self%figure%current)%degrees, host=self)
   endsubroutine range_value


   subroutine set_time_data(self, option, on)
   !< `set xdata|ydata|y2data|x2data [time]` (`option` the option word): the data of that axis read as times with the
   !< timefmt (`on`), or as numbers; the axis ticked and labelled as times or numbers.
   class(script_state), intent(inout) :: self   !< Interpreter.
   character(len=*),     intent(in)    :: option !< Option word, `xdata`, `y2da`, ...
   logical,              intent(in)    :: on     !< Time data.
   character(len=2)                    :: axis   !< Axis name.

   axis = option(1:index(option, 'd') - 1)
   select case (trim(axis))
   case ('x')
      self%time_data(1) = on
   case ('y')
      self%time_data(2) = on
   case ('y2')
      self%time_data(3) = on
   case ('x2')
      self%time_data(4) = on
   endselect
   call self%figure%set_time_axes(trim(axis), on=on, timefmt=self%timefmt)
   endsubroutine set_time_data


   subroutine load_data(self, data, file, iostat, iomsg, keep_text, skip, content)
   !< Load the data file `file`, or the datablock it names (`$DATA`), with the `set datafile` options; `skip` its first
   !< lines not read (gnuplot `skip N`); `content` the rows of a pseudo-file (`'+'`) instead.
   class(script_state),          intent(in)           :: self      !< Interpreter.
   type(datafile_object),         intent(inout)        :: data      !< Data.
   character(len=*),              intent(in)           :: file      !< File or datablock name.
   integer(I4P),                  intent(out)          :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg     !< Error message.
   logical,                       intent(in), optional :: keep_text !< Keep the cell texts.
   integer(I4P),                  intent(in), optional :: skip      !< First lines not read.
   character(len=*),              intent(in), optional :: content   !< Rows of a pseudo-file.
   character(len=:), allocatable                       :: lines     !< Datablock lines.
   logical                                             :: found     !< Datablock found.
   logical                                             :: md        !< Read as Markdown tables.
   integer(I4P)                                        :: k         !< A mesh item.

   if (index(file, MESH_DATA) == 1 .and. .not. present(content)) then
      ! the rows of a mesh item, in memory
      iostat = 0_I4P
      iomsg = ''
      k = 0_I4P
      read(file(len(MESH_DATA) + 1:), *, iostat=iostat) k
      if (iostat == 0_I4P .and. allocated(self%mesh_sources)) then
         if (k >= 1_I4P .and. k <= size(self%mesh_sources, kind=I4P)) then
            call data%load_rows(file, self%mesh_sources(k)%rows, self%mesh_sources(k)%block)
            return
         endif
      endif
      call fail('no data '//file, iostat, iomsg)
      return
   endif
   if (present(content)) then
      call data%load(file, iostat, iomsg, separator='', missing='', comments='#', keep_text=keep_text, content=content)
   elseif (self%symbols%is_array(file)) then
      ! an array: the index and the value of each element, as gnuplot's `plot A`
      call data%load(file, iostat, iomsg, separator='', missing=self%missing, comments=self%comments, &
                     keep_text=keep_text, content=self%symbols%array_data(file), skip=skip)
   elseif (is_datablock(file)) then
      call self%symbols%string_of(file, lines, found)
      if (.not. found) then
         call fail('no datablock '//file, iostat, iomsg)
         return
      endif
      call data%load(file, iostat, iomsg, separator=self%separator, missing=self%missing, comments=self%comments, &
                     keep_text=keep_text, content=lines, skip=skip, markdown=self%datafile_markdown)
   else
      ! a Markdown file by its extension, or any file with `set datafile markdown` (foresight)
      md = self%datafile_markdown
      if (len(file) > 3) md = md .or. file(len(file) - 2:) == '.md' .or. file(len(file) - 2:) == '.MD'
      if (len(file) > 9) md = md .or. file(len(file) - 8:) == '.markdown'
      call cached_load(data, file, iostat, iomsg, self%separator, self%missing, self%comments, keep_text, skip, md)
   endif
   endsubroutine load_data

   subroutine cached_load(data, file, iostat, iomsg, separator, missing, comments, keep_text, skip, markdown)
   !< A data file loaded as `datafile_object%load` loads it, from `data_cache` when it was parsed with the same options
   !< and its fingerprint (size and content hash, foresight_fingerprint) is unchanged; parsed and kept otherwise (the
   !< least recently used entry replaced). A file changed between two reads is read again: what is reused is what the
   !< file holds.
   type(datafile_object),         intent(inout)        :: data      !< Data.
   character(len=*),              intent(in)           :: file      !< File name.
   integer(I4P),                  intent(out)          :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg     !< Error message.
   character(len=*),              intent(in)           :: separator !< Cell separator characters.
   character(len=*),              intent(in)           :: missing   !< Missing data string.
   character(len=*),              intent(in)           :: comments  !< Comment characters.
   logical,                       intent(in), optional :: keep_text !< Keep the cell texts.
   integer(I4P),                  intent(in), optional :: skip      !< First lines not read.
   logical,                       intent(in)           :: markdown  !< Read as Markdown tables.
   integer(I8P)                                        :: fp(2)     !< The file's fingerprint now.
   integer(I4P)                                        :: sk        !< `skip` (-1: absent).
   logical                                             :: kt        !< `keep_text`.
   integer(I4P)                                        :: k, slot   !< Entry, the one used.

   kt = .false.
   if (present(keep_text)) kt = keep_text
   sk = -1_I4P
   if (present(skip)) sk = skip
   fp = file_fingerprint(file)
   data_cache_clock = data_cache_clock + 1_I8P
   if (fp(1) >= 0_I8P) then
      do k = 1_I4P, DATA_CACHE_SIZE
         associate(e => data_cache(k))
            if (.not. allocated(e%file)) cycle
            if (e%file /= file .or. e%separator /= separator .or. e%missing /= missing .or. e%comments /= comments) cycle
            if ((e%keep_text .neqv. kt) .or. (e%markdown .neqv. markdown) .or. e%skip /= sk) cycle
            if (any(e%fp /= fp)) cycle
            data = e%data
            e%used = data_cache_clock
            iostat = 0_I4P
            iomsg = ''
            return
         endassociate
      enddo
   endif
   call data%load(file, iostat, iomsg, separator=separator, missing=missing, comments=comments, keep_text=keep_text, &
                  skip=skip, markdown=markdown)
   if (iostat /= 0_I4P .or. fp(1) < 0_I8P) return
   slot = 1_I4P
   do k = 1_I4P, DATA_CACHE_SIZE ! the same file and options parsed before, else a free entry, else the oldest
      if (.not. allocated(data_cache(k)%file)) then
         slot = k
         exit
      endif
      if (data_cache(k)%used < data_cache(slot)%used) slot = k
   enddo
   do k = 1_I4P, DATA_CACHE_SIZE
      if (.not. allocated(data_cache(k)%file)) cycle
      if (data_cache(k)%file == file .and. data_cache(k)%separator == separator .and. &
          data_cache(k)%missing == missing .and. data_cache(k)%comments == comments .and. &
          (data_cache(k)%keep_text .eqv. kt) .and. (data_cache(k)%markdown .eqv. markdown) .and. &
          data_cache(k)%skip == sk) slot = k
   enddo
   associate(e => data_cache(slot))
      e%file = file
      e%separator = separator
      e%missing = missing
      e%comments = comments
      e%keep_text = kt
      e%markdown = markdown
      e%skip = sk
      e%fp = fp
      e%used = data_cache_clock
      e%data = data
   endassociate
   endsubroutine cached_load


   subroutine register_file(self, file)
   !< Remember `file` among the data files read (once), not a datablock.
   class(script_state), intent(inout) :: self  !< Interpreter.
   character(len=*),     intent(in)    :: file  !< Data file.
   type(token_object)                  :: entry !< New entry.
   integer(I4P)                        :: f     !< Counter.

   if (is_datablock(file) .or. self%symbols%is_array(file)) return
   do f = 1_I4P, size(self%data_files, kind=I4P)
      if (self%data_files(f)%text == file) return
   enddo
   entry%text = file
   call push(self%data_files, entry)
   endsubroutine register_file


   subroutine save_output(self, iostat, iomsg)
   !< Render the figure to the current output; the format follows its extension. The figure's link maps run in this
   !< interpreter meanwhile (they may call its function blocks): its `host`, null again after.
   class(script_state),          intent(inout), target :: self !< Interpreter.
   integer(I4P),                  intent(out)   :: iostat  !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg   !< Error message.
   integer(I4P)                                 :: refresh !< Figure refresh to restore.

   iostat = 0_I4P
   iomsg = ''
   if (self%term_name == 'unknown') then
      ! nothing written: the figure laid out for its ranges
      self%figure%host => self
      call self%figure%measure
      self%figure%host => null()
      call plot_ranges(self)
      return
   endif
   if (self%output /= '-') then
      select case (extension(self%output))
      case ('svg', 'png', 'html', 'htm', 'pdf', 'tex', 'txt')
      case default
         call fail('unsupported output "'//self%output//'" (supported: .svg, .png, .html, .pdf, .tex, .txt, -)', iostat, iomsg)
         return
      endselect
   endif
   self%figure%clear_screen = self%live_refresh > 0_I4P
   refresh = self%figure%refresh
   if (refresh == 0_I4P) call self%figure%set_refresh(self%live_refresh)
   self%figure%host => self
   call self%figure%save(self%output, iostat=iostat, iomsg=iomsg)
   self%figure%host => null()
   call self%figure%set_refresh(refresh)
   if (iostat /= 0_I4P) return
   self%drew = .true.
   call plot_ranges(self)
   endsubroutine save_output


   subroutine plot_ranges(self)
   !< gnuplot's GPVAL_{X,Y,X2,Y2,CB}_{MIN,MAX} after a plot: the ranges of the current panel's axes as drawn (a reversed
   !< axis from its start), x2 the x axis's when it is not used, y2 and cb a reversed largest range when not (gnuplot's
   !< VERYLARGE, the half of the largest double).
   class(script_state), intent(inout) :: self      !< Interpreter.
   real(R8P), parameter                :: VERYLARGE = huge(1.0_R8P) / 2.0_R8P !< gnuplot's unset range end.

   if (.not. allocated(self%figure%panels)) return
   if (self%figure%current < 1_I4P .or. self%figure%current > size(self%figure%panels, kind=I4P)) return
   associate(panel => self%figure%panels(self%figure%current))
      call set_pair('X', panel%xaxis%lo, panel%xaxis%hi)
      call set_pair('Y', panel%yaxis%lo, panel%yaxis%hi)
      if (panel%x2_active) then
         call set_pair('X2', panel%x2axis%lo, panel%x2axis%hi)
      else
         call set_pair('X2', panel%xaxis%lo, panel%xaxis%hi)
      endif
      if (panel%y2_active) then
         call set_pair('Y2', panel%y2axis%lo, panel%y2axis%hi)
      else
         call set_pair('Y2', VERYLARGE, -VERYLARGE)
      endif
      if (panel%cbaxis%has_data) then
         call set_pair('CB', panel%cbaxis%lo, panel%cbaxis%hi)
      else
         call set_pair('CB', VERYLARGE, -VERYLARGE)
      endif
   endassociate
   contains
      subroutine set_pair(axis, lo, hi)
      !< GPVAL_<axis>_MIN and _MAX.
      character(len=*), intent(in) :: axis !< Axis name.
      real(R8P),        intent(in) :: lo   !< Range start.
      real(R8P),        intent(in) :: hi   !< Range end.

      call self%symbols%set_value('GPVAL_'//axis//'_MIN', lo, is_int=.false.)
      call self%symbols%set_value('GPVAL_'//axis//'_MAX', hi, is_int=.false.)
      endsubroutine set_pair
   endsubroutine plot_ranges


   pure function is_cntrparam_word(word) result(yes)
   !< Whether `word` is an option of `set cntrparam`.
   character(len=*), intent(in) :: word !< Word.
   logical                      :: yes  !< An option.

   yes = keyword(word, 'points', 1_I4P) .or. keyword(word, 'firstlinetype', 5_I4P) .or. keyword(word, 'sorted', 4_I4P) &
         .or. keyword(word, 'unsorted', 6_I4P) .or. keyword(word, 'linear', 2_I4P) .or. &
         keyword(word, 'cubicspline', 1_I4P) .or. keyword(word, 'bspline', 1_I4P) .or. keyword(word, 'order', 1_I4P) &
         .or. keyword(word, 'levels', 2_I4P)
   endfunction is_cntrparam_word


   pure subroutine fix_range(axis)
   !< The range of `axis` fixed as it is (gnuplot `unset autoscale`): its set ends, else the effective ones.
   type(axis_object), intent(inout) :: axis !< Axis.

   if (.not. axis%min_fixed) axis%min_user = axis%lo
   if (.not. axis%max_fixed) axis%max_user = axis%hi
   axis%min_fixed = .true.
   axis%max_fixed = .true.
   endsubroutine fix_range


   pure function latex_title(title, formula) result(text)
   !< An automatic title for LaTeX, as gnuplot's texify_title: a function's in math (`$...$`), a data file's with
   !< LaTeX's reserved characters `#$%^&_{}\` escaped by a backslash.
   character(len=*), intent(in)  :: title   !< Title.
   logical,          intent(in)  :: formula !< A function's.
   character(len=:), allocatable :: text    !< Title for LaTeX.
   integer(I4P)                  :: k       !< Character.

   if (formula) then
      text = '$'//title//'$'
      return
   endif
   text = ''
   do k = 1_I4P, len(title, kind=I4P)
      if (index('#$%^&_{}'//achar(92), title(k:k)) > 0) text = text//achar(92)
      text = text//title(k:k)
   enddo
   endfunction latex_title


   pure subroutine item_auto_title(text, first, file_last, last, written, quote, spec, using, title)
   !< The automatic title of a data item, gnuplot's: the item as written from its file (characters `first` to
   !< `file_last` of the statement `text`) through its data options (index, every, using, matrix, skip: up to `last`);
   !< inline data as '-' or "-"; from the file `written` in its `quote` and the `using` `spec` when the positions are
   !< not the text's (binary items rewritten). A subroutine with its arguments: nvfortran 26.9 broke the data of the
   !< plot through an internal function of plot_items returning the title.
   character(len=*),              intent(in)  :: text      !< Statement.
   integer(I4P),                  intent(in)  :: first     !< First character of the file.
   integer(I4P),                  intent(in)  :: file_last !< Its last character.
   integer(I4P),                  intent(in)  :: last      !< Last character of the data options.
   character(len=*),              intent(in)  :: written   !< The file as written.
   character(len=*),              intent(in)  :: quote     !< Its quote.
   character(len=*),              intent(in)  :: spec      !< The using spec as written.
   character(len=*),              intent(in)  :: using     !< The using keyword as written.
   character(len=:), allocatable, intent(out) :: title     !< Title.

   if (first < 1_I4P .or. last > len(text, kind=I4P) .or. last < first) then
      title = trim(quote)//written//trim(quote)
      if (len(spec) > 0) title = title//' '//using//' '//spec
   elseif (index(written, '$FS_INLINE_S') == 1) then
      title = "'-'"//text(file_last + 1_I4P:last)
   elseif (index(written, '$FS_INLINE_D') == 1) then
      title = '"-"'//text(file_last + 1_I4P:last)
   else
      title = text(first:last)
   endif
   endsubroutine item_auto_title


   pure function sector_values(rows_values, vertex_rows) result(values)
   !< Per vertex values of sectors from their rows' (`vertex_rows`, 0 a separator: NaN).
   real(R8P),    intent(in) :: rows_values(:) !< Value of each data row.
   integer(I4P), intent(in) :: vertex_rows(:) !< Row of each vertex.
   real(R8P), allocatable   :: values(:)      !< Value of each vertex.
   integer(I4P)             :: k              !< Vertex counter.

   allocate(values(size(vertex_rows)))
   values = ieee_value(1.0_R8P, ieee_quiet_nan)
   do k = 1_I4P, size(vertex_rows, kind=I4P)
      if (vertex_rows(k) > 0_I4P .and. vertex_rows(k) <= size(rows_values, kind=I4P)) values(k) = rows_values(vertex_rows(k))
   enddo
   endfunction sector_values


   pure function exact_real(v) result(text)
   !< `v` written to its last bit (17 significant digits), read back the same.
   real(R8P), intent(in)         :: v    !< Value.
   character(len=:), allocatable :: text !< Text.
   character(len=32)             :: buf  !< Buffer.

   write(buf, '(ES25.17E3)') v
   text = trim(adjustl(buf))
   endfunction exact_real


   pure function axis_span(axis, values) result(span)
   !< The length of `axis` as gnuplot's 3D splines read it while the data come: its set range, else the values' extent
   !< (1 for an empty one).
   type(axis_object), intent(in) :: axis      !< Axis.
   real(R8P),         intent(in) :: values(:) !< Values of the item.
   real(R8P)                     :: span      !< Length.

   if (axis%min_fixed .and. axis%max_fixed) then
      span = abs(axis%max_user - axis%min_user)
   else
      span = 0.0_R8P
      if (any(ieee_is_finite(values))) span = maxval(values, mask=ieee_is_finite(values)) - &
                                              minval(values, mask=ieee_is_finite(values))
   endif
   if (span == 0.0_R8P) span = 1.0_R8P
   endfunction axis_span


   pure subroutine smooth_scans3d(series, w, mode, samples, ranges)
   !< Each scan of a 3D `series` smoothed by gnuplot's do_3d_cubic (foresight_smooth's spline_curve3d, `mode`
   !< csplines or acsplines, weights `w`), `samples` points each, a break between scans; the per point colors follow.
   type(series_object), intent(inout) :: series    !< Series.
   real(R8P),           intent(in)    :: w(:)      !< Weights of the points.
   character(len=*),    intent(in)    :: mode      !< Smoothing.
   integer(I4P),        intent(in)    :: samples   !< Points per smoothed scan.
   real(R8P),           intent(in)    :: ranges(:) !< Axis lengths.
   real(R8P), allocatable             :: xs(:), ys(:), zs(:) !< A smoothed scan.
   real(R8P), allocatable             :: nx(:), ny(:), nz(:) !< The new points.
   integer(I4P), allocatable          :: scans(:,:) !< The new scans.
   integer(I4P), allocatable          :: idx(:)     !< Points of a curve.
   integer(I4P)                       :: c          !< Curve counter.
   integer(I4P)                       :: k          !< Point counter.
   integer(I4P)                       :: m          !< Points.
   integer(I4P)                       :: nsc        !< Data scans.
   integer(I4P)                       :: npts       !< Points per scan.
   integer(I4P)                       :: ncurves    !< Curves: scans, then the crossing ones of a grid.
   logical                            :: grid       !< Scans of one length.

   if (.not. allocated(series%scans)) return
   nsc = size(series%scans, 2, kind=I4P)
   npts = series%scans(2, 1) - series%scans(1, 1) + 1_I4P
   ! a grid (scans of one length): its crossing curves through the data points too, smoothed as the scans (gnuplot
   ! makes them before smoothing)
   grid = nsc > 1_I4P
   if (grid) grid = all(series%scans(2, :) - series%scans(1, :) + 1_I4P == npts)
   ncurves = nsc
   if (grid) ncurves = nsc + npts
   allocate(nx(0), ny(0), nz(0), scans(2, ncurves))
   m = 0_I4P
   do c = 1_I4P, ncurves
      if (c <= nsc) then
         idx = [(k, k = series%scans(1, c), series%scans(2, c))]
      else
         idx = [(series%scans(1, k) + c - nsc - 1_I4P, k = 1_I4P, nsc)]
      endif
      call spline_curve3d(mode, series%x(idx), series%y(idx), series%z(idx), w(idx), samples, ranges, xs, ys, zs)
      if (m > 0_I4P) then
         nx = [nx, ieee_value(1.0_R8P, ieee_quiet_nan)]
         ny = [ny, ieee_value(1.0_R8P, ieee_quiet_nan)]
         nz = [nz, ieee_value(1.0_R8P, ieee_quiet_nan)]
         m = m + 1_I4P
      endif
      scans(:, c) = [m + 1_I4P, m + size(xs, kind=I4P)]
      nx = [nx, xs]
      ny = [ny, ys]
      nz = [nz, zs]
      m = m + size(xs, kind=I4P)
   enddo
   series%x = nx
   series%y = ny
   series%z = nz
   series%scans = scans
   ! the data scans the grid; the crossing curves drawn as they are (as a function's)
   series%grid_scans = nsc
   if (allocated(series%scan_sets)) series%scan_sets = [series%scan_sets(1:nsc), (series%scan_sets(1), k = 1_I4P, &
                                                                                 ncurves - nsc)]
   if (allocated(series%zvalues)) series%zvalues = nz
   if (allocated(series%colors)) deallocate(series%colors)
   endsubroutine smooth_scans3d


   pure subroutine map_points(series, mapping, degrees)
   !< The points of a 3D `series` read in spherical (`mapping` 1: theta, phi, r) or cylindrical (2: theta, z, r)
   !< coordinates made cartesian, as gnuplot's get_3ddata: x = r cos(theta) cos(phi), y = r sin(theta) cos(phi),
   !< z = r sin(phi); x = r cos(theta), y = r sin(theta), z the second. Angles in degrees with `degrees`.
   type(series_object), intent(inout) :: series  !< Series.
   integer(I4P),        intent(in)    :: mapping !< Mapping.
   logical,             intent(in)    :: degrees !< Angles in degrees.
   real(R8P)                          :: a       !< First column (theta) [rad].
   real(R8P)                          :: b       !< Second column.
   real(R8P)                          :: r       !< Radius.
   real(R8P)                          :: unit    !< Angle unit [rad].
   integer(I4P)                       :: i       !< Point counter.

   unit = 1.0_R8P
   if (degrees) unit = 4.0_R8P * atan(1.0_R8P) / 180.0_R8P
   ! scalar loops, not vectorized: gfortran's vector sin and cos (glibc's libmvec) are not correctly rounded, and the
   ! last digit decides the range of the axes (sin(pi/2) 1, as gnuplot's)
!GCC$ novector
   do i = 1_I4P, size(series%x, kind=I4P)
      a = series%x(i) * unit
      b = series%y(i)
      r = series%z(i)
      if (mapping == 1_I4P) then
         b = b * unit
         series%x(i) = r * cos(a) * cos(b)
         series%y(i) = r * sin(a) * cos(b)
         series%z(i) = r * sin(b)
      else
         series%x(i) = r * cos(a)
         series%y(i) = r * sin(a)
         series%z(i) = b
      endif
   enddo
   endsubroutine map_points


   pure subroutine set_heights(series, z, scans, sets, grid, read)
   !< Give `series` its heights `z` and its `scans` (first and last point of each) in their datasets `sets`, the first
   !< `grid` of them its surface grid, `read` from data (gnuplot keeps those last first).
   type(series_object), intent(inout) :: series     !< Series.
   real(R8P),           intent(in)    :: z(:)       !< Heights.
   integer(I4P),        intent(in)    :: scans(:,:) !< Scans.
   integer(I4P),        intent(in)    :: sets(:)    !< Their datasets.
   integer(I4P),        intent(in)    :: grid       !< Grid scans.
   logical,             intent(in)    :: read       !< Read from data.

   series%z = z
   series%scans = scans
   series%scan_sets = sets
   series%grid_scans = grid
   series%data_scans = read
   series%sampled_scans = .not. read
   endsubroutine set_heights


   pure subroutine append_text(buffer, used, piece)
   !< Append `piece` to `buffer(1:used)`, doubling its length as needed: a long text built in linear time.
   character(len=:), allocatable, intent(inout) :: buffer !< Text, valid up to `used`.
   integer(I4P),                  intent(inout) :: used   !< Its length used.
   character(len=*),              intent(in)    :: piece  !< Text appended.
   character(len=:), allocatable                :: bigger !< Grown text.

   if (.not. allocated(buffer)) then
      allocate(character(len=max(4096, 2 * len(piece))) :: buffer)
      used = 0_I4P
   endif
   if (used + len(piece) > len(buffer)) then
      allocate(character(len=max(2 * len(buffer), used + len(piece))) :: bigger)
      bigger(1:used) = buffer(1:used)
      buffer = bigger ! (not move_alloc: nvfortran gives a deferred-length TO a wrong length, #3 bug 22)
   endif
   buffer(used + 1:used + len(piece)) = piece
   used = used + len(piece, kind=I4P)
   endsubroutine append_text


   pure subroutine using_parts(spec, parts)
   !< The fields of a using spec as written, split at the colons outside parentheses and quotes (as parse_using).
   character(len=*),              intent(in)  :: spec     !< Specification.
   character(len=:), allocatable, intent(out) :: parts(:) !< Fields, blank padded.
   integer(I4P)                               :: n        !< Fields.
   integer(I4P)                               :: k        !< Character counter.
   integer(I4P)                               :: start    !< Field start.
   integer(I4P)                               :: depth    !< Parenthesis depth.
   character(len=1)                           :: quote    !< Open quote, blank if none.

   n = 1_I4P
   depth = 0_I4P
   quote = ' '
   do k = 1_I4P, len(spec, kind=I4P)
      if (quote /= ' ') then
         if (spec(k:k) == quote) quote = ' '
      elseif (spec(k:k) == '"' .or. spec(k:k) == "'") then
         quote = spec(k:k)
      elseif (spec(k:k) == '(') then
         depth = depth + 1_I4P
      elseif (spec(k:k) == ')') then
         depth = depth - 1_I4P
      elseif (spec(k:k) == ':' .and. depth == 0_I4P) then
         n = n + 1_I4P
      endif
   enddo
   allocate(character(len=max(1, len(spec))) :: parts(n))
   parts(:) = ''
   n = 1_I4P
   depth = 0_I4P
   quote = ' '
   start = 1_I4P
   do k = 1_I4P, len(spec, kind=I4P)
      if (quote /= ' ') then
         if (spec(k:k) == quote) quote = ' '
      elseif (spec(k:k) == '"' .or. spec(k:k) == "'") then
         quote = spec(k:k)
      elseif (spec(k:k) == '(') then
         depth = depth + 1_I4P
      elseif (spec(k:k) == ')') then
         depth = depth - 1_I4P
      elseif (spec(k:k) == ':' .and. depth == 0_I4P) then
         parts(n) = spec(start:k - 1_I4P)
         n = n + 1_I4P
         start = k + 1_I4P
      endif
   enddo
   parts(n) = spec(start:)
   endsubroutine using_parts


   pure function replace_colons(spec) result(words)
   !< The fields of a using spec as blank separated words (the count of its fields by word_count).
   character(len=*), intent(in)  :: spec  !< Specification.
   character(len=:), allocatable :: words !< Fields, one word each.
   character(len=:), allocatable :: parts(:) !< Fields.
   integer(I4P)                  :: k     !< Field counter.

   call using_parts(spec, parts)
   words = ''
   do k = 1_I4P, size(parts, kind=I4P)
      words = words//' x'
   enddo
   endfunction replace_colons


   pure function top_colon(text) result(colon)
   !< Position of the first `:` outside quotes and parentheses, 0 if none.
   character(len=*), intent(in) :: text  !< Text.
   integer(I4P)                 :: colon !< Position.
   character(len=1)             :: quote !< Open quote, blank if none.
   integer(I4P)                 :: depth !< Parenthesis depth.
   integer(I4P)                 :: i     !< Character counter.

   colon = 0_I4P
   quote = ' '
   depth = 0_I4P
   do i = 1_I4P, len(text, kind=I4P)
      if (quote /= ' ') then
         if (text(i:i) == quote) quote = ' '
      elseif (text(i:i) == '"' .or. text(i:i) == "'") then
         quote = text(i:i)
      elseif (text(i:i) == '(') then
         depth = depth + 1_I4P
      elseif (text(i:i) == ')') then
         depth = depth - 1_I4P
      elseif (text(i:i) == ':' .and. depth == 0_I4P) then
         colon = i
         return
      endif
   enddo
   endfunction top_colon


   pure function is_datablock(word) result(yes)
   !< Whether `word` names a datablock: `$`, then a letter or `_`, then letters, digits, `_` (gnuplot `$DATA`).
   character(len=*), intent(in) :: word !< Word.
   logical                      :: yes  !< A datablock name.
   character(len=*), parameter  :: LETTERS = UNAME_START

   yes = len(word) >= 2
   if (yes) yes = word(1:1) == '$' .and. scan(word(2:2), LETTERS) > 0
   if (yes) yes = verify(word(2:), UNAME_CHARS) == 0
   endfunction is_datablock


   pure function string_variable_of(symbols, name) result(yes)
   !< Whether `name` is a string variable of `symbols`.
   type(symbols_object), intent(in) :: symbols !< Symbols.
   character(len=*),     intent(in) :: name    !< Name.
   logical                          :: yes     !< A string variable.
   character(len=:), allocatable    :: text    !< Its value.

   call symbols%string_of(name, text, yes)
   endfunction string_variable_of


   pure subroutine push_local(list, item)
   !< Append `item` to `list`, through a temporary (nvfortran 26.9: see foresight_tokens push).
   type(local_state), allocatable, intent(inout) :: list(:)  !< List.
   type(local_state),              intent(in)    :: item     !< New item.
   type(local_state), allocatable                :: grown(:) !< List, one more.
   integer(I4P)                                  :: n        !< Items before the push.

   if (.not. allocated(list)) allocate(list(0))
   n = size(list, kind=I4P)
   allocate(grown(n + 1_I4P))
   if (n > 0_I4P) grown(1:n) = list
   grown(n + 1_I4P) = item
   call move_alloc(grown, list)
   endsubroutine push_local


   pure function last_semicolon(line) result(k)
   !< Position of the last `;` of `line` outside quotes (a statement separator), 0 if none.
   character(len=*), intent(in) :: line  !< Logical line.
   integer(I4P)                 :: k     !< Position.
   character                    :: quote !< Open quote, blank if none.
   integer(I4P)                 :: i     !< Character counter.

   k = 0_I4P
   quote = ' '
   i = 0_I4P
   do while (i < len(line, kind=I4P))
      i = i + 1_I4P
      if (quote /= ' ') then
         if (line(i:i) == '\' .and. quote == '"') then
            i = i + 1_I4P
         elseif (line(i:i) == quote) then
            quote = ' '
         endif
      elseif (line(i:i) == '"' .or. line(i:i) == "'") then
         quote = line(i:i)
      elseif (line(i:i) == '#') then
         exit
      elseif (line(i:i) == ';') then
         k = i
      endif
   enddo
   endfunction last_semicolon


   function heredoc(line, name, terminator) result(yes)
   !< Whether `line` starts a datablock, `$NAME << WORD` (blanks optional around `<<`, a comment after WORD), giving
   !< its `name` (`$NAME`) and `terminator`.
   character(len=*),              intent(in)    :: line       !< Logical line.
   character(len=:), allocatable, intent(inout) :: name       !< Datablock name.
   character(len=:), allocatable, intent(inout) :: terminator !< Terminating word.
   logical                                      :: yes        !< A datablock start.
   character(len=:), allocatable                :: t          !< Line without leading blanks.
   integer(I4P)                                 :: k          !< `<<` position.
   integer(I4P)                                 :: e          !< Word end.
   character(len=:), allocatable                :: rest       !< Text after `<<`.

   yes = .false.
   t = trim(adjustl(line))
   k = index(t, '<<', kind=I4P)
   if (k < 3_I4P) return
   if (.not. is_datablock(trim(t(1:k - 1_I4P)))) return
   rest = trim(adjustl(t(k + 2_I4P:)))
   e = scan(rest, ' #'//achar(9), kind=I4P) - 1_I4P
   if (e < 0_I4P) e = len(rest, kind=I4P)
   if (e == 0_I4P) return
   if (verify(rest(1:e), UNAME_CHARS) /= 0) return
   name = trim(t(1:k - 1_I4P))
   terminator = rest(1:e)
   yes = .true.
   endfunction heredoc


   pure function for_follows(statement, command) result(yes)
   !< Whether `statement`, after its `command` word, goes on with `for [`.
   character(len=*), intent(in)  :: statement !< Statement.
   character(len=*), intent(in)  :: command   !< Its first word.
   logical                       :: yes       !< `for [` follows.
   character(len=:), allocatable :: rest      !< Text after the command.

   rest = trim(adjustl(statement))
   rest = trim(adjustl(rest(len(command) + 1:)))
   yes = leading_word(rest) == 'for'
   if (.not. yes) return
   rest = trim(adjustl(rest(4:)))
   yes = .false.
   if (len(rest) > 0) yes = rest(1:1) == '['
   endfunction for_follows


   pure function leading_word(text) result(word)
   !< The letters starting `text` (blanks skipped): `do`, `if`, `while`, `else`, `for`, `break`.
   character(len=*), intent(in)  :: text !< Text.
   character(len=:), allocatable :: word !< Leading word.
   character(len=:), allocatable :: t    !< Text without leading blanks.
   integer(I4P)                  :: e    !< First character after the word.

   t = trim(adjustl(text))
   e = verify(t, UNAME_START, kind=I4P)
   if (e == 0_I4P) e = len(t, kind=I4P) + 1_I4P
   word = t(1:e - 1_I4P)
   endfunction leading_word


   pure function inline_name(quote, n) result(name)
   !< The datablock of the `n`-th inline data item `'-'` of a line: `$FS_INLINE_S<n>` quoted by `'`, `$FS_INLINE_D<n>`
   !< by `"` (the auto title written back as the item was).
   character(len=1), intent(in)  :: quote !< Quote of the item.
   integer(I4P),     intent(in)  :: n     !< Item order.
   character(len=:), allocatable :: name  !< Datablock name.

   name = '$FS_INLINE_D'
   if (quote == "'") name = '$FS_INLINE_S'
   name = name//int_str(int(n, I8P))
   endfunction inline_name


   pure subroutine inline_items(line, rewritten, quotes)
   !< The inline data items `'-'` of the plot, replot, fit and stats statements of a line: `rewritten` with each one as
   !< its datablock (`inline_name`), `quotes` the quote of each (one character per item, empty if none), in order.
   character(len=*),              intent(in)  :: line      !< Logical line.
   character(len=:), allocatable, intent(out) :: rewritten !< Line with the datablock names.
   character(len=:), allocatable, intent(out) :: quotes    !< Quote of each item.
   character(len=:), allocatable              :: part      !< A statement rewritten.
   character(len=1)                           :: quote     !< Open quote, blank if none.
   integer(I4P)                               :: a         !< Statement start.
   integer(I4P)                               :: i         !< Character counter.
   integer(I4P)                               :: depth     !< Bracket depth.

   rewritten = ''
   quotes = ''
   if (index(line, '-') == 0) then
      rewritten = line
      return
   endif
   quote = ' '
   depth = 0_I4P
   a = 1_I4P
   do i = 1_I4P, len(line, kind=I4P) + 1_I4P
      if (i <= len(line, kind=I4P)) then
         if (quote /= ' ') then
            if (line(i:i) == quote) quote = ' '
            cycle
         endif
         select case (line(i:i))
         case ("'", '"')
            quote = line(i:i)
            cycle
         case ('(', '[', '{')
            depth = depth + 1_I4P
            cycle
         case (')', ']', '}')
            depth = depth - 1_I4P
            cycle
         case (';')
            if (depth /= 0_I4P) cycle
         case default
            cycle
         endselect
      endif
      ! a statement ends at i
      call inline_statement(line(a:i - 1_I4P), quotes, part)
      rewritten = rewritten//part
      if (i <= len(line, kind=I4P)) rewritten = rewritten//';'
      a = i + 1_I4P
   enddo
   endsubroutine inline_items


   pure subroutine inline_statement(line, quotes, rewritten)
   !< The inline data items of a plot, replot, fit or stats statement, `quotes` extended with theirs (see
   !< `inline_items`). An item is `'-'` or `"-"` where a file is expected: first, or after a comma, past inline ranges
   !< and `for [...]`; for fit, after a blank.
   character(len=*),              intent(in)    :: line      !< Statement.
   character(len=:), allocatable, intent(inout) :: quotes    !< Quote of each item.
   character(len=:), allocatable, intent(out)   :: rewritten !< Statement with the datablock names.
   character(len=:), allocatable              :: word      !< Command word.
   integer(I4P)                               :: i         !< Character counter.
   integer(I4P)                               :: e         !< Closing bracket or quote.
   integer(I4P)                               :: depth     !< Parentheses depth.
   logical                                    :: expect    !< A file item may start here.
   character(len=:), allocatable              :: after     !< The statement from its first word.

   rewritten = line
   if (index(line, '-') == 0) return
   word = leading_word(line)
   if (len(word) == 0) return
   ! `set palette file '-'`: its file the inline data that follow (a `set palette` statement, not a `"-"` within the
   ! string of another option, such as a title)
   if (keyword(word, 'set', 2_I4P) .and. index(line, 'palette') > 0) then
      after = adjustl(line)
      i = index(after, ' ', kind=I4P)
      if (i == 0_I4P) return
      if (.not. keyword(leading_word(after(i:)), 'palette', 3_I4P)) return
      i = index(line, "file '-'", kind=I4P)
      if (i == 0_I4P) i = index(line, 'file "-"', kind=I4P)
      if (i > 0_I4P) then
         quotes = quotes//line(i + 5_I4P:i + 5_I4P)
         rewritten = line(1:i + 4_I4P)//inline_name(line(i + 5_I4P:i + 5_I4P), len(quotes, kind=I4P))// &
                     line(i + 8_I4P:)
      endif
      return
   endif
   if (.not. (keyword(word, 'plot', 1_I4P) .or. keyword(word, 'replot', 3_I4P) .or. word == 'fit' .or. &
              keyword(word, 'stats', 2_I4P) .or. keyword(word, 'splot', 2_I4P) .or. word == 'vfill' .or. &
              word == 'vgfill')) return
   i = index(line, word, kind=I4P) + len(word, kind=I4P)
   rewritten = line(1:i - 1)
   expect = .true.
   depth = 0_I4P
   do while (i <= len(line, kind=I4P))
      associate(c => line(i:i))
         if (c == ' ' .or. c == achar(9)) then
            rewritten = rewritten//c
            ! fit's file follows its function, a blank apart
            if (word == 'fit' .and. depth == 0_I4P) expect = .true.
         elseif (c == '[' .and. expect) then
            ! an inline range or the iteration of `for`
            e = matching(line, i)
            if (e == 0_I4P) e = len(line, kind=I4P)
            rewritten = rewritten//line(i:e)
            i = e
         elseif (expect .and. i + 2_I4P <= len(line, kind=I4P) .and. index(line(i:), 'for') == 1) then
            rewritten = rewritten//'for'
            i = i + 2_I4P
         elseif ((c == "'" .or. c == '"') .and. expect .and. i + 2_I4P <= len(line, kind=I4P)) then
            expect = .false.
            if (line(i + 1_I4P:i + 2_I4P) == '-'//c) then
               quotes = quotes//c
               rewritten = rewritten//inline_name(c, len(quotes, kind=I4P))
               i = i + 2_I4P
            else
               e = i + index(line(i + 1_I4P:), c, kind=I4P)
               if (e == i) e = len(line, kind=I4P)
               rewritten = rewritten//line(i:e)
               i = e
            endif
         elseif (c == "'" .or. c == '"') then
            ! a string: skipped whole
            e = i + index(line(i + 1_I4P:), c, kind=I4P)
            if (e == i) e = len(line, kind=I4P)
            rewritten = rewritten//line(i:e)
            i = e
         else
            expect = .false.
            if (c == '(' .or. c == '[' .or. c == '{') depth = depth + 1_I4P
            if (c == ')' .or. c == ']' .or. c == '}') depth = depth - 1_I4P
            if (c == ',' .and. depth == 0_I4P) expect = .true.
            rewritten = rewritten//c
         endif
      endassociate
      i = i + 1_I4P
   enddo
   endsubroutine inline_statement


   pure function matching(text, open) result(close)
   !< Position of the bracket closing the one at `open` (`(`, `[` or `{`), quotes and nesting respected; 0 if none.
   character(len=*), intent(in) :: text  !< Text.
   integer(I4P),     intent(in) :: open  !< Opening bracket.
   integer(I4P)                 :: close !< Closing bracket.
   character(len=1)             :: left  !< Opening bracket.
   character(len=1)             :: right !< Closing bracket.
   character(len=1)             :: quote !< Open quote, blank if none.
   integer(I4P)                 :: depth !< Nesting.

   left = text(open:open)
   right = merge(')', merge(']', '}', left == '['), left == '(')
   quote = ' '
   depth = 0_I4P
   close = open
   do while (close <= len(text, kind=I4P))
      if (quote /= ' ') then
         if (quote == '"' .and. text(close:close) == '\') then
            close = close + 1_I4P
         elseif (text(close:close) == quote) then
            quote = ' '
         endif
      elseif (text(close:close) == '"' .or. text(close:close) == "'") then
         quote = text(close:close)
      elseif (text(close:close) == left) then
         depth = depth + 1_I4P
      elseif (text(close:close) == right) then
         depth = depth - 1_I4P
         if (depth == 0_I4P) return
      endif
      close = close + 1_I4P
   enddo
   close = 0_I4P
   endfunction matching


   function block_body(text, body, rest) result(ok)
   !< `{ body } rest`: the body and the text after the closing brace.
   character(len=*),              intent(in)  :: text !< Text starting with `{`.
   character(len=:), allocatable, intent(out) :: body !< Body.
   character(len=:), allocatable, intent(out) :: rest !< After the block.
   logical                                    :: ok   !< A block found.
   integer(I4P)                               :: close !< Closing brace.

   body = ''
   rest = text
   ok = .false.
   if (len(text) == 0) return
   if (text(1:1) /= '{') return
   close = matching(text, 1_I4P)
   if (close == 0_I4P) return
   body = text(2:close - 1_I4P)
   rest = trim(adjustl(text(close + 1_I4P:)))
   ok = .true.
   endfunction block_body


   pure subroutine autoscale_axis(axis, ends, fix)
   !< `axis` autoscaled at its `ends` (min, max), not extended to the ticks with `fix` (gnuplot `set autoscale`).
   type(axis_object), intent(inout) :: axis    !< Axis.
   logical,           intent(in)    :: ends(2) !< min, max autoscaled.
   logical,           intent(in)    :: fix     !< Ends at the data.

   if (ends(1)) axis%min_fixed = .false.
   if (ends(2)) axis%max_fixed = .false.
   if (fix) axis%noextend = .true.
   endsubroutine autoscale_axis


   function old_if(statement) result(yes)
   !< Whether `statement` is gnuplot's old one-line `if (condition) command` (no block after the condition).
   character(len=*), intent(in)  :: statement !< Statement.
   logical                       :: yes       !< An old if.
   character(len=:), allocatable :: rest      !< Text after `if`.
   character(len=:), allocatable :: inside    !< Condition.
   character(len=:), allocatable :: after     !< Text after the condition.

   yes = leading_word(statement) == 'if'
   if (.not. yes) return
   rest = trim(adjustl(statement))
   rest = trim(adjustl(rest(3:)))
   yes = parenthesized(rest, inside, after)
   if (yes) yes = len_trim(after) > 0
   if (yes) yes = adjustl(after) /= '{' .and. index(adjustl(after), '{') /= 1
   endfunction old_if


   pure function same_line_end(text, statements, s) result(e)
   !< The last of `statements` (from `s`) on the same line of `text` as statement `s`.
   character(len=*),   intent(in) :: text          !< Text the statements come from.
   type(token_object), intent(in) :: statements(:) !< Statements, with their places in `text`.
   integer(I4P),       intent(in) :: s             !< First statement.
   integer(I4P)                   :: e             !< Last on its line.

   e = s
   do while (e < size(statements, kind=I4P))
      if (index(text(statements(e)%last + 1:statements(e + 1_I4P)%first - 1), new_line('a')) > 0) exit
      e = e + 1_I4P
   enddo
   endfunction same_line_end


   function parenthesized(text, inside, rest) result(ok)
   !< `( inside ) rest`.
   character(len=*),              intent(in)  :: text   !< Text starting with `(`.
   character(len=:), allocatable, intent(out) :: inside !< Inside the parentheses.
   character(len=:), allocatable, intent(out) :: rest   !< After them.
   logical                                    :: ok     !< Found.
   integer(I4P)                               :: close  !< Closing parenthesis.

   inside = ''
   rest = text
   ok = .false.
   if (len(text) == 0) return
   if (text(1:1) /= '(') return
   close = matching(text, 1_I4P)
   if (close == 0_I4P) return
   inside = text(2:close - 1_I4P)
   rest = trim(adjustl(text(close + 1_I4P:)))
   ok = len_trim(inside) > 0
   endfunction parenthesized


   pure function mentions(text, name) result(yes)
   !< Whether the identifier `name` appears in `text` (not as part of a longer identifier).
   character(len=*), intent(in) :: text !< Text.
   character(len=*), intent(in) :: name !< Identifier.
   logical                      :: yes  !< Mentioned.
   character(len=*), parameter  :: WORD = UNAME_CHARS
   integer(I4P)                 :: k    !< Occurrence.
   integer(I4P)                 :: from !< Search start.

   yes = .false.
   from = 1_I4P
   do
      k = index(text(from:), name, kind=I4P)
      if (k == 0_I4P) return
      k = from + k - 1_I4P
      yes = .true.
      if (k > 1_I4P) yes = scan(text(k - 1_I4P:k - 1_I4P), WORD) == 0
      if (yes .and. k + len(name) <= len(text)) then
         yes = scan(text(k + len(name):k + len(name)), WORD) == 0
      endif
      if (yes) return
      from = k + 1_I4P
   enddo
   endfunction mentions


   pure subroutine split_words(text, words)
   !< The blank-separated words of `text` (blanks, tabs, new lines), as gnuplot's words() and word().
   character(len=*),                intent(in)  :: text     !< Text.
   type(token_object), allocatable, intent(out) :: words(:) !< Words.
   type(token_object)                           :: word     !< One word.
   integer(I4P)                                 :: i        !< Character counter.
   integer(I4P)                                 :: start    !< Word start.

   allocate(words(0))
   i = 1_I4P
   do while (i <= len(text, kind=I4P))
      if (scan(text(i:i), ' '//achar(9)//achar(10)//achar(13)) > 0) then
         i = i + 1_I4P
         cycle
      endif
      start = i
      do while (i <= len(text, kind=I4P))
         if (scan(text(i:i), ' '//achar(9)//achar(10)//achar(13)) > 0) exit
         i = i + 1_I4P
      enddo
      word%text = text(start:i - 1_I4P)
      call push(words, word)
   enddo
   endsubroutine split_words


   pure subroutine split_range(text, parts)
   !< `a:b[:c]` cut at the colons outside parentheses and quotes.
   character(len=*),              intent(in)  :: text     !< Range.
   character(len=:), allocatable, intent(out) :: parts(:) !< Ends.
   character(len=1)                           :: quote    !< Open quote, blank if none.
   integer(I4P)                               :: depth    !< Parenthesis depth.
   integer(I4P)                               :: start    !< Part start.
   integer(I4P)                               :: i        !< Character counter.
   integer(I4P)                               :: n        !< Parts.
   integer(I4P)                               :: cuts(4)  !< Part starts.

   quote = ' '
   depth = 0_I4P
   n = 1_I4P
   cuts(1) = 1_I4P
   do i = 1_I4P, len(text, kind=I4P)
      if (quote /= ' ') then
         if (text(i:i) == quote) quote = ' '
      elseif (text(i:i) == '"' .or. text(i:i) == "'") then
         quote = text(i:i)
      elseif (text(i:i) == '(') then
         depth = depth + 1_I4P
      elseif (text(i:i) == ')') then
         depth = depth - 1_I4P
      elseif (text(i:i) == ':' .and. depth == 0_I4P .and. n < 4_I4P) then
         n = n + 1_I4P
         cuts(n) = i + 1_I4P
      endif
   enddo
   allocate(character(len=len(text)) :: parts(n))
   do i = 1_I4P, n
      start = cuts(i)
      if (i < n) then
         parts(i) = text(start:cuts(i + 1_I4P) - 2_I4P)
      else
         parts(i) = text(start:)
      endif
   enddo
   endsubroutine split_range


   subroutine default_styles(self)
   !< gnuplot's default arrow styles (none) and rectangle style (filled with the page color, bordered black).
   class(script_state), intent(inout) :: self  !< Interpreter.
   type(shape_object)                 :: fresh !< Default object (not a constructor: see `apply_arrow_style`).

   if (allocated(self%arrow_styles)) deallocate(self%arrow_styles)
   allocate(self%arrow_styles(0))
   self%rectangle_style = fresh
   self%rectangle_style%style%border = .true.
   self%rectangle_style%style%fill = FILL_SOLID
   self%rectangle_style%style%density = 1.0_R8P
   self%rectangle_style%style%color = 'white'
   self%rectangle_style%style%border_color = 'black'
   endsubroutine default_styles


   subroutine expand_backquotes(statement, expanded, iostat, iomsg)
   !< gnuplot's command substitution: each `` `command` `` outside single quotes replaced by the command's standard
   !< output, its trailing newline dropped; in double quotes a backslash escapes the next character (`` \` ``, `\"`).
   character(len=*),              intent(in)  :: statement !< Statement.
   character(len=:), allocatable, intent(out) :: expanded  !< Statement substituted.
   integer(I4P),                  intent(out) :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out) :: iomsg     !< Error message.
   character(len=:), allocatable              :: output    !< Command output.
   character(len=1)                           :: quote     !< Open quote, blank if none.
   integer(I4P)                               :: i         !< Character counter.
   integer(I4P)                               :: close     !< Closing backquote.
   integer(I4P)                               :: status    !< Exit status.

   iostat = 0_I4P
   iomsg = ''
   expanded = ''
   quote = ' '
   i = 1_I4P
   do while (i <= len(statement, kind=I4P))
      if (quote == "'") then
         if (statement(i:i) == "'") quote = ' '
      elseif (statement(i:i) == "'" .and. quote == ' ') then
         quote = "'"
      elseif (quote == '"' .and. statement(i:i) == '\' .and. i < len(statement, kind=I4P)) then
         ! an escaped character, as it is: the string reader takes the escape
         expanded = expanded//statement(i:i + 1_I4P)
         i = i + 2_I4P
         cycle
      elseif (statement(i:i) == '"') then
         quote = merge(' ', '"', quote == '"')
      elseif (statement(i:i) == '#' .and. quote == ' ') then
         ! a comment: as it is
         expanded = expanded//statement(i:)
         return
      elseif (statement(i:i) == '`') then
         close = index(statement(i + 1_I4P:), '`', kind=I4P)
         if (close == 0_I4P) then
            call fail('unmatched ` (command substitution)', iostat, iomsg)
            return
         endif
         flush(output_unit)
         call command_output(statement(i + 1_I4P:i + close - 1_I4P), output, status)
         if (len(output) > 0) then
            if (output(len(output):len(output)) == new_line('a')) output = output(1:len(output) - 1)
         endif
         expanded = expanded//output
         i = i + close + 1_I4P
         cycle
      endif
      expanded = expanded//statement(i:i)
      i = i + 1_I4P
   enddo
   endsubroutine expand_backquotes


   pure function closing_bracket(s, open) result(close)
   !< Position of the `]` closing the `[` at `open` in `s` (quotes and nested brackets skipped), 0 if none.
   character(len=*), intent(in) :: s     !< Text.
   integer(I4P),     intent(in) :: open  !< Opening bracket.
   integer(I4P)                 :: close !< Closing bracket.
   character(len=1)             :: quote !< Open quote, blank if none.
   integer(I4P)                 :: depth !< Bracket depth.

   quote = ' '
   depth = 0_I4P
   do close = open, len(s, kind=I4P)
      if (quote /= ' ') then
         if (s(close:close) == quote) quote = ' '
         cycle
      endif
      select case (s(close:close))
      case ('"', "'")
         quote = s(close:close)
      case ('[')
         depth = depth + 1_I4P
      case (']')
         depth = depth - 1_I4P
         if (depth == 0_I4P) return
      endselect
   enddo
   close = 0_I4P
   endfunction closing_bracket


   pure subroutine split_arguments(text, parts)
   !< `text` cut at the commas outside quotes, parentheses and brackets (`print a, sprintf("%d,%d", 1, 2)`); no text
   !< is no part.
   character(len=*),                intent(in)  :: text     !< Text.
   type(token_object), allocatable, intent(out) :: parts(:) !< Parts, trimmed.
   type(token_object)                           :: part     !< One part.
   character(len=1)                             :: quote    !< Open quote, blank if none.
   integer(I4P)                                 :: depth    !< Parenthesis and bracket depth.
   integer(I4P)                                 :: start    !< Part start.
   integer(I4P)                                 :: i        !< Character counter.

   allocate(parts(0))
   if (len_trim(text) == 0) return
   quote = ' '
   depth = 0_I4P
   start = 1_I4P
   i = 1_I4P
   do while (i <= len(text, kind=I4P))
      if (quote /= ' ') then
         if (quote == '"' .and. text(i:i) == '\') then
            i = i + 1_I4P
         elseif (text(i:i) == quote) then
            quote = ' '
         endif
      else
         select case (text(i:i))
         case ('"', "'")
            quote = text(i:i)
         case ('(', '[', '{')
            ! braces: gnuplot's complex constants {re, im}
            depth = depth + 1_I4P
         case (')', ']', '}')
            depth = max(0_I4P, depth - 1_I4P)
         case (',')
            if (depth == 0_I4P) then
               part%text = trim(adjustl(text(start:i - 1_I4P)))
               call push(parts, part)
               start = i + 1_I4P
            endif
         endselect
      endif
      i = i + 1_I4P
   enddo
   part%text = trim(adjustl(text(start:)))
   call push(parts, part)
   endsubroutine split_arguments


   pure function after_command(statement) result(rest)
   !< Text of `statement` after its first word.
   character(len=*), intent(in)  :: statement !< Statement.
   character(len=:), allocatable :: rest      !< Remaining text.
   integer(I4P)                  :: i         !< First blank after the command word.

   rest = trim(adjustl(statement))
   i = scan(rest, ' '//achar(9), kind=I4P)
   if (i == 0_I4P) then
      rest = ''
   else
      rest = trim(adjustl(rest(i:)))
   endif
   endfunction after_command


   function axes_argument(tokens, axes, iostat, iomsg) result(ok)
   !< Optional axes names after a `logscale` option (default all: `xyy2cbx2`); a base other than 10 is an error.
   type(token_object),            intent(in)  :: tokens(:) !< Option tokens.
   character(len=:), allocatable, intent(out) :: axes      !< Axes letters.
   integer(I4P),                  intent(out) :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out) :: iomsg     !< Error message.
   logical                                    :: ok        !< Success.

   iostat = 0_I4P
   iomsg = ''
   axes = 'xyy2cbx2'
   ok = .true.
   if (size(tokens) >= 2) then
      axes = tokens(2)%text
      if (.not. valid_axes(axes)) then
         call fail('logscale: axes among x, y, y2, cb, x2 expected (e.g. y or xy2), found "'//axes//'"', iostat, iomsg)
         ok = .false.
         return
      endif
   endif
   if (size(tokens) >= 3) then
      if (tokens(3)%text /= '10' .or. size(tokens) > 3) then
         call fail('logscale: only base 10 is supported', iostat, iomsg)
         ok = .false.
      endif
   endif
   endfunction axes_argument


   function style_code(name) result(code)
   !< Style code of a full style name.
   character(len=*), intent(in) :: name !< Full style name.
   integer(I4P)                 :: code !< Style code.

   code = style_with(name)
   endfunction style_code


   pure function smooth_name(word) result(name)
   !< Full name of the `smooth` filter `word`, full or abbreviated as gnuplot 6.0 reads it (its `plot_smooth_tbl`, in
   !< order: `f` frequency, `cum` cumulative, `mcs` mcsplines, `fnor` fnormal, ...); `word` itself if no filter.
   character(len=*), intent(in)  :: word !< Filter word.
   character(len=:), allocatable :: name !< Full filter name.
   character(len=*), parameter :: TABLE(15) = [character(len=12) :: 'a$csplines', 'bins', 'b$ezier', 'c$splines', &
                                               's$bezier', 'u$nique', 'unwrap', 'f$requency', 'cum$ulative', &
                                               'k$density', 'cn$ormal', 'mcs$plines', 'fnor$mal', 'z$sort', 'path']
   integer :: k !< Table entry.

   name = word
   do k = 1, size(TABLE)
      if (gnuplot_abbreviates(word, trim(TABLE(k)))) then
         name = TABLE(k)(1:index(TABLE(k), '$') - 1)//TABLE(k)(index(TABLE(k), '$') + 1:)
         name = trim(name)
         return
      endif
   enddo
   endfunction smooth_name


   pure function canonical_style(word) result(style)
   !< Full gnuplot style name of `word` (full or abbreviated), empty if unsupported.
   character(len=*), intent(in)  :: word  !< Style word.
   character(len=:), allocatable :: style !< Full style name.

   style = style_name(word)
   ! gnuplot's `with table`, the rows written as text (`set table`)
   if (word == 'table') style = 'table'
   endfunction canonical_style


   pure function change_extension(file, ext) result(renamed)
   !< `file` with its extension replaced by `ext` (appended if none).
   character(len=*), intent(in)  :: file    !< File name.
   character(len=*), intent(in)  :: ext     !< New extension.
   character(len=:), allocatable :: renamed !< Renamed file.
   integer(I4P)                  :: dot     !< Last dot.
   integer(I4P)                  :: slash   !< Last slash.

   dot = index(file, '.', back=.true., kind=I4P)
   slash = index(file, '/', back=.true., kind=I4P)
   if (dot > slash) then
      renamed = file(1:dot)//ext
   else
      renamed = file//'.'//ext
   endif
   endfunction change_extension


   pure function extension(file) result(ext)
   !< Lower case extension of `file`, empty if none.
   character(len=*), intent(in)  :: file !< File name.
   character(len=:), allocatable :: ext  !< Extension.
   integer(I4P)                  :: dot  !< Last dot.
   integer(I4P)                  :: i    !< Counter.

   dot = index(file, '.', back=.true., kind=I4P)
   ext = ''
   if (dot == 0_I4P) return
   ext = file(dot + 1_I4P:)
   do i = 1_I4P, len(ext, kind=I4P)
      if (ext(i:i) >= 'A' .and. ext(i:i) <= 'Z') ext(i:i) = achar(iachar(ext(i:i)) + 32)
   enddo
   endfunction extension


   pure function is_multiplot_option(tokens) result(is)
   !< Whether the statement is `set|unset multiplot ...`.
   type(token_object), intent(in) :: tokens(:) !< Statement tokens.
   logical                        :: is        !< It is.

   is = .false.
   if (size(tokens) >= 2) is = keyword(tokens(2)%text, 'multiplot', 5_I4P)
   endfunction is_multiplot_option


   pure subroutine resolve_colors(tokens, iostat, iomsg)
   !< Replace each color string of a statement, a string after `rgb`, `lc`, `fc`, `tc` or `background` (and their
   !< long forms), by its SVG color, as gnuplot reads it (`gnuplot_color`): `"green"` is `#00ff00`, gnuplot's, not
   !< SVG's `#008000`. A string that is no color fails as gnuplot.
   type(token_object),            intent(inout) :: tokens(:) !< Tokens.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   character(len=:), allocatable                :: color     !< SVG color.
   character(len=:), allocatable                :: w         !< Previous word.
   logical                                      :: ok        !< A color.
   integer(I4P)                                 :: i         !< Token counter.

   iostat = 0_I4P
   iomsg = ''
   do i = 2_I4P, size(tokens, kind=I4P)
      if (tokens(i)%kind /= TOKEN_STRING .or. tokens(i - 1_I4P)%kind /= TOKEN_WORD) cycle
      w = tokens(i - 1_I4P)%text
      if (.not. (keyword(w, 'rgbcolor', 3_I4P) .or. w == 'lc' .or. keyword(w, 'linecolor', 5_I4P) .or. &
                 w == 'fc' .or. keyword(w, 'fillcolor', 5_I4P) .or. w == 'tc' .or. keyword(w, 'textcolor', 5_I4P) .or. &
                 keyword(w, 'background', 5_I4P))) cycle
      call gnuplot_color(tokens(i)%text, color, ok)
      ! gnuplot reads "#RRGGBB" by its hex digits, whatever follows (clipobject.dem's "#DDAA00' @fs")
      if (.not. ok .and. len(tokens(i)%text) > 7) then
         if (tokens(i)%text(1:1) == '#' .and. verify(tokens(i)%text(2:7), '0123456789abcdefABCDEF') == 0) then
            if (len(tokens(i)%text) >= 9) then
               if (verify(tokens(i)%text(8:9), '0123456789abcdefABCDEF') == 0) then
                  call gnuplot_color(tokens(i)%text(1:9), color, ok)
               else
                  call gnuplot_color(tokens(i)%text(1:7), color, ok)
               endif
            else
               call gnuplot_color(tokens(i)%text(1:7), color, ok)
            endif
         endif
      endif
      if (.not. ok) then
         call fail('unrecognized color name "'//tokens(i)%text//'" and not a string "#AARRGGBB" or "0xAARRGGBB"', &
                   iostat, iomsg)
         return
      endif
      tokens(i)%text = color
   enddo
   endsubroutine resolve_colors


   pure function coordinate_system(word) result(system)
   !< The coordinate system `word` abbreviates (gnuplot's fir$st, sec$ond, gr$aph, sc$reen, char$acter), empty if none.
   character(len=*), intent(in)  :: word   !< Word.
   character(len=:), allocatable :: system !< System name.

   system = ''
   if (keyword(word, 'first', 3_I4P)) system = 'first'
   if (keyword(word, 'second', 3_I4P)) system = 'second'
   if (keyword(word, 'graph', 2_I4P)) system = 'graph'
   if (keyword(word, 'screen', 2_I4P)) system = 'screen'
   if (keyword(word, 'character', 4_I4P)) system = 'character'
   endfunction coordinate_system


   function next_integer(tokens, i, value, iostat, iomsg, symbols, host) result(ok)
   !< Advance `i` to the next token, which must be an integer.
   type(token_object),            intent(in)    :: tokens(:) !< Tokens.
   integer(I4P),                  intent(inout) :: i         !< Token counter.
   integer(I4P),                  intent(out)   :: value     !< Integer.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   type(symbols_object),          intent(in), optional :: symbols !< User variables: a constant expression too.
   class(expression_host), intent(inout), optional :: host !< Interpreter running the expressions (function blocks).
   logical                                      :: ok        !< Success.
   character(len=:), allocatable                :: word      !< Token text.

   value = 0_I4P
   ok = next_word(tokens, i, word, iostat, iomsg)
   if (.not. ok) return
   ok = verify(word, '0123456789+-') == 0 .and. scan(word, '0123456789') > 0
   if (ok) then
      read(word, *, iostat=iostat) value
      ok = iostat == 0_I4P
   elseif (present(symbols)) then
      ! a constant expression, `lc i` in a plot for
      block
         real(R8P)                     :: v       !< Value.
         character(len=:), allocatable :: message !< Not a constant.
         integer(I4P)                  :: status  !< Constant status.

         call symbols%constant(word, v, status, message, host=host)
         if (status == 0_I4P) ok = abs(v) < 2.0e9_R8P
         if (ok) ok = v == aint(v)
         if (ok) value = int(v, I4P)
      endblock
   endif
   if (.not. ok) call fail('an integer was expected, found "'//word//'"', iostat, iomsg)
   endfunction next_integer


   function clip_words(panel, tokens, on, iostat, iomsg) result(ok)
   !< gnuplot `set clip` (`on`) and `unset clip` words after the option: `points`, `one`, `two`, `radial` (polar:
   !< accepted, foresight clips at the plot area); bare `set clip` is `points`, bare `unset clip` all of them.
   type(axes_object),             intent(inout) :: panel     !< Panel.
   type(token_object),            intent(in)    :: tokens(:) !< Option tokens.
   logical,                       intent(in)    :: on        !< `set`, else `unset`.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   logical                                      :: ok        !< Success.
   integer(I4P)                                 :: k         !< Token counter.

   iostat = 0_I4P
   iomsg = ''
   ok = .true.
   if (size(tokens) == 1) then
      panel%clip_points = on
      if (.not. on) then
         panel%clip_one = .false.
         panel%clip_two = .false.
      endif
      return
   endif
   do k = 2_I4P, size(tokens, kind=I4P)
      select case (tokens(k)%text)
      case ('points')
         panel%clip_points = on
      case ('one')
         panel%clip_one = on
      case ('two')
         panel%clip_two = on
      case ('radial')
         continue
      case default
         call fail('clip: points, one, two or radial expected, not "'//tokens(k)%text//'"', iostat, iomsg)
         ok = .false.
         return
      endselect
   enddo
   endfunction clip_words


   function next_real(tokens, i, value, iostat, iomsg, symbols, host) result(ok)
   !< Advance `i` to the next token, which must be a number.
   type(token_object),            intent(in)    :: tokens(:) !< Tokens.
   integer(I4P),                  intent(inout) :: i         !< Token counter.
   real(R8P),                     intent(out)   :: value     !< Number.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   type(symbols_object),          intent(in), optional :: symbols !< User variables: a constant expression too.
   class(expression_host), intent(inout), optional :: host !< Interpreter running the expressions (function blocks).
   logical                                      :: ok        !< Success.
   character(len=:), allocatable                :: word      !< Token text.

   value = 0.0_R8P
   ok = next_word(tokens, i, word, iostat, iomsg)
   if (.not. ok) return
   ok = to_number(word, value)
   if (.not. ok .and. present(symbols)) then
      ! a constant expression, `lw w`
      block
         character(len=:), allocatable :: message !< Not a constant.
         integer(I4P)                  :: status  !< Constant status.

         call symbols%constant(word, value, status, message, host=host)
         ok = status == 0_I4P
      endblock
   endif
   if (.not. ok) call fail('a number was expected, found "'//word//'"', iostat, iomsg)
   endfunction next_real


   function next_length(tokens, i, px, iostat, iomsg) result(ok)
   !< Advance `i` to the next token, a length of gnuplot's cairo terminals: a number in inches, or followed by its unit
   !< (`8.5cm`, `3in`, `240pt`, the unit joined or the next token), as pixels (96 to the inch).
   type(token_object),            intent(in)    :: tokens(:) !< Tokens.
   integer(I4P),                  intent(inout) :: i         !< Token counter.
   real(R8P),                     intent(out)   :: px        !< Length [px].
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   logical                                      :: ok        !< Success.
   character(len=:), allocatable                :: word      !< Token text.
   character(len=:), allocatable                :: unit      !< Unit.
   real(R8P)                                    :: value     !< Number.
   integer(I4P)                                 :: k         !< End of the number.

   px = 0.0_R8P
   ok = next_word(tokens, i, word, iostat, iomsg)
   if (.not. ok) return
   k = verify(word, '0123456789.+-eE', kind=I4P) - 1_I4P
   if (k < 0_I4P) k = len(word, kind=I4P)
   ! an exponent letter of `cm`-less numbers is fine, the `e` of a unit never starts it
   unit = word(k + 1_I4P:)
   ok = to_number(word(1:k), value)
   if (ok .and. len(unit) == 0 .and. i < size(tokens, kind=I4P)) then
      if (is_word(tokens(i + 1_I4P)%text, 'cm in inch pt')) then
         i = i + 1_I4P
         unit = tokens(i)%text
      endif
   endif
   if (.not. ok) then
      call fail('a length was expected, found "'//word//'"', iostat, iomsg)
      return
   endif
   select case (unit)
   case ('', 'in', 'inch')
      px = value * 96.0_R8P
   case ('cm')
      px = value * 96.0_R8P / 2.54_R8P
   case ('pt')
      px = value * 96.0_R8P / 72.0_R8P
   case default
      ok = .false.
      call fail('a length unit cm, in or pt was expected, found "'//unit//'"', iostat, iomsg)
   endselect
   endfunction next_length


   function next_word(tokens, i, word, iostat, iomsg) result(ok)
   !< Advance `i` to the next token, which must be a bare word.
   type(token_object),            intent(in)    :: tokens(:) !< Tokens.
   integer(I4P),                  intent(inout) :: i         !< Token counter.
   character(len=:), allocatable, intent(out)   :: word      !< Token text.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   logical                                      :: ok        !< Success.

   iostat = 0_I4P
   iomsg = ''
   word = ''
   ok = .false.
   if (i + 1_I4P > size(tokens, kind=I4P)) then
      call fail('"'//tokens(i)%text//'" needs an argument', iostat, iomsg)
      return
   endif
   i = i + 1_I4P
   word = tokens(i)%text
   if (tokens(i)%kind /= TOKEN_WORD) then
      call fail('"'//tokens(i - 1_I4P)%text//'" needs a bare argument, found "'//word//'"', iostat, iomsg)
      return
   endif
   ok = .true.
   endfunction next_word


   function no_more(tokens, from, iostat, iomsg) result(ok)
   !< Error if tokens exist from position `from` on (unsupported sub-options).
   type(token_object),            intent(in)  :: tokens(:) !< Tokens.
   integer(I4P),                  intent(in)  :: from      !< First position that must be empty.
   integer(I4P),                  intent(out) :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out) :: iomsg     !< Error message.
   logical                                    :: ok        !< Success.

   iostat = 0_I4P
   iomsg = ''
   ok = size(tokens, kind=I4P) < from
   if (.not. ok) call fail('"'//tokens(1)%text//'": unsupported sub-option "'//tokens(from)%text//'"', iostat, iomsg)
   endfunction no_more


   pure subroutine split_using(spec, fields)
   !< The fields of a `using` specification as written, split at the colons outside parentheses, brackets and quotes
   !< (`1:($2*2):"name"` gives `1`, `($2*2)`, `"name"`); none for an empty one.
   character(len=*),              intent(in)  :: spec      !< `using` specification.
   character(len=:), allocatable, intent(out) :: fields(:) !< Fields.
   integer(I4P)                                :: depth     !< Parenthesis depth.
   integer(I4P)                                :: n         !< Fields.
   integer(I4P)                                :: k         !< Character counter.
   integer(I4P)                                :: pass      !< 1 counts, 2 fills.
   integer(I4P)                                :: from      !< First character of the field.
   integer(I4P)                                :: longest   !< Longest field.
   character(len=1)                            :: quote     !< Open quote, blank if none.

   longest = 0_I4P
   n = 0_I4P
   if (len_trim(spec) == 0) then
      allocate(character(len=0) :: fields(0))
      return
   endif
   do pass = 1_I4P, 2_I4P
      if (pass == 2_I4P) allocate(character(len=longest) :: fields(n))
      n = 0_I4P
      depth = 0_I4P
      quote = ' '
      from = 1_I4P
      do k = 1_I4P, len_trim(spec, kind=I4P) + 1_I4P
         if (k <= len_trim(spec, kind=I4P)) then
            if (quote /= ' ') then
               if (spec(k:k) == quote) quote = ' '
               cycle
            endif
            select case (spec(k:k))
            case ('"', "'")
               quote = spec(k:k)
               cycle
            case ('(', '[')
               depth = depth + 1_I4P
               cycle
            case (')', ']')
               depth = depth - 1_I4P
               cycle
            case (':')
               if (depth > 0_I4P) cycle
            case default
               cycle
            endselect
         endif
         n = n + 1_I4P
         if (pass == 1_I4P) then
            longest = max(longest, k - from)
         else
            fields(n) = trim(adjustl(spec(from:k - 1_I4P)))
         endif
         from = k + 1_I4P
      enddo
   enddo
   endsubroutine split_using


   subroutine parse_using(spec, fields, iostat, iomsg, degrees, symbols, sampled, host)
   !< `using` specification: 1 to 6 colon separated fields, each a column number (0 is the point number) or a
   !< parenthesized expression (with the user variables and functions of `symbols`), as in gnuplot; `sampled` names the
   !< sample variables of a pseudo-file (columns 1 and 2).
   character(len=*),                     intent(in)  :: spec      !< Specification.
   type(expression_object), allocatable, intent(out) :: fields(:) !< Fields.
   character(len=:), allocatable,        intent(out) :: iomsg     !< Error message.
   integer(I4P),                         intent(out) :: iostat    !< 0 on success.
   logical,                              intent(in)  :: degrees   !< Angles of the expressions in degrees.
   type(symbols_object),                 intent(inout) :: symbols !< User variables and functions.
   character(len=*),           optional, intent(in)  :: sampled   !< Sample variables of a pseudo-file.
   class(expression_host), intent(inout), optional :: host !< Interpreter running the expressions (function blocks).
   type(expression_object)                           :: field     !< Current field.
   character(len=:), allocatable                     :: text      !< Current field text (a copy: nvfortran 26.9
                                                                  !< blanks an associate name of a substring).
   integer(I4P)                                      :: start     !< Field start.
   integer(I4P)                                      :: finish    !< Field end.
   integer(I4P)                                      :: depth     !< Parenthesis depth.
   integer(I4P)                                      :: c         !< Column.
   character(len=1)                                  :: quote     !< Open quote, blank if none.

   iostat = 0_I4P
   iomsg = ''
   allocate(fields(0))
   ! first the variables any field assigns, read when run by every field, before it too (gnuplot evaluates the fields
   ! in order, row after row: `(r):(dr = $2, r = r + dr, dr)` reads the r of the previous row)
   if (index(spec, '=') > 0) then
      start = 1_I4P
      do while (start <= len(spec) + 1)
         depth = 0_I4P
         quote = ' '
         finish = start
         do while (finish <= len(spec))
            if (quote /= ' ') then
               if (spec(finish:finish) == quote) quote = ' '
            elseif (spec(finish:finish) == '"' .or. spec(finish:finish) == "'") then
               quote = spec(finish:finish)
            else
               if (spec(finish:finish) == '(') depth = depth + 1_I4P
               if (spec(finish:finish) == ')') depth = depth - 1_I4P
               if (spec(finish:finish) == ':' .and. depth == 0_I4P) exit
            endif
            finish = finish + 1_I4P
         enddo
         text = spec(start:finish - 1_I4P)
         if (text(1:min(1, len(text))) == '(' .and. index(text, '=') > 0) then
            ! errors are reported by the pass below
            call field%compile(text, iostat, iomsg, degrees=degrees, symbols=symbols, sampled=sampled)
            if (iostat == 0_I4P) call symbols%learn_assigned(field)
            iostat = 0_I4P
            iomsg = ''
         endif
         start = finish + 1_I4P
      enddo
   endif
   start = 1_I4P
   do while (start <= len(spec) + 1)
      ! the field ends at the first ':' outside parentheses (a ?: inside an expression is not a separator)
      depth = 0_I4P
      quote = ' '
      finish = start
      do while (finish <= len(spec))
         if (quote /= ' ') then
            if (spec(finish:finish) == quote) quote = ' '
         elseif (spec(finish:finish) == '"' .or. spec(finish:finish) == "'") then
            quote = spec(finish:finish)
         else
            if (spec(finish:finish) == '(') depth = depth + 1_I4P
            if (spec(finish:finish) == ')') depth = depth - 1_I4P
            if (spec(finish:finish) == ':' .and. depth == 0_I4P) exit
         endif
         finish = finish + 1_I4P
      enddo
      text = spec(start:finish - 1_I4P)
      if (len(text) > 0 .and. verify(text, '0123456789') == 0 .and. len(text) < 10) then
         read(text, *) c
         call field%set_column(c)
      elseif (text == '-1' .or. text == '-2') then
         ! gnuplot's pseudo-columns: the block (-1) and the dataset (-2) of the point, from 0
         call field%compile('(column('//text//'))', iostat, iomsg, degrees=degrees, symbols=symbols, sampled=sampled)
         if (iostat /= 0_I4P) then
            iomsg = 'using: '//iomsg
            return
         endif
      elseif (is_quoted(text)) then
         ! a column header name, gnuplot `using 1:"residual"`
         call field%set_name(text(2:len(text) - 1))
      elseif (text(1:min(1, len(text))) == '(') then
         ! compiled first, so that an unbalanced expression gets the precise syntax error
         call field%compile(text, iostat, iomsg, degrees=degrees, symbols=symbols, sampled=sampled)
         if (iostat /= 0_I4P) then
            iomsg = 'using: '//iomsg
            return
         endif
         ! a variable a field assigns read when run by the next ones, `(Total = $2+$3, ...):($4/Total)`, as gnuplot
         call symbols%learn_assigned(field)
         ! an expression starting with a parenthesis is read whole, `($1+$2+$3)/3`, as gnuplot's (its expression
         ! parser takes all of it)
      elseif (constant_column(text, host)) then
         ! a constant expression, `using 1:i` in a plot for: a number is the column, a string a header name
         continue
      else
         call fail('using: field "'//text//'" is neither a column number, a "header" nor a parenthesized '// &
                   'expression (write ($2*1e3), not $2*1e3)', iostat, iomsg)
         return
      endif
      call push(fields, field)
      start = finish + 1_I4P
   enddo
   ! the styles check their own fields; `with table` writes any number of them, as gnuplot
   if (size(fields) > 100) call fail('using: "'//spec//'" has more than 100 fields', iostat, iomsg)
   contains
      pure function is_quoted(text) result(yes)
      !< Whether `text` is one quoted string, single or double quotes.
      character(len=*), intent(in) :: text !< Field.
      logical                      :: yes  !< Quoted.

      yes = len(text) >= 2
      if (yes) yes = (text(1:1) == '"' .or. text(1:1) == "'") .and. text(len(text):len(text)) == text(1:1) .and. &
                     index(text(2:len(text) - 1), text(1:1)) == 0
      endfunction is_quoted


      function constant_column(expression, host) result(ok)
      !< Whether `expression` is a constant giving a column (a whole number >= 0) or a header name; `field` set to it.
      !< `host` an argument: nvfortran 26.9 misreads host optional dummies in internal procedures.
      character(len=*),       intent(in)              :: expression !< Field text.
      class(expression_host), intent(inout), optional :: host       !< Interpreter running it.
      logical                       :: ok         !< A constant column.
      character(len=:), allocatable :: value      !< Its value.
      character(len=:), allocatable :: message    !< Not a constant.
      integer(I4P)                  :: status     !< Constant status.
      logical                       :: is_string  !< A string.
      real(R8P)                     :: v          !< Number.

      ok = .false.
      call symbols%text_of(expression, value, is_string, status, message, degrees=degrees, host=host)
      if (status /= 0_I4P) return
      if (is_string) then
         call field%set_name(value)
         ok = .true.
         return
      endif
      call symbols%constant(expression, v, status, message, degrees=degrees, host=host)
      if (status /= 0_I4P) return
      if (v < 0.0_R8P .or. v > 1.0e9_R8P .or. v /= aint(v)) return
      call field%set_column(int(v, I4P))
      ok = .true.
      endfunction constant_column
   endsubroutine parse_using


   pure subroutine apply_line_style(styles, id, line, colors)
   !< Apply the line style `id` to `line`: its defined properties; an undefined style is the linetype `id`, as gnuplot.
   type(line_style_object), intent(in)    :: styles(:) !< Defined styles.
   integer(I4P),            intent(in)    :: id        !< Style number.
   type(line_style_object), intent(inout) :: line      !< Line properties.
   character(len=9),        intent(in), optional :: colors(:) !< Active linetype colors (`set colorsequence`).
   integer(I4P)                           :: s         !< Counter.

   do s = 1_I4P, size(styles, kind=I4P)
      if (styles(s)%id /= id) cycle
      if (allocated(styles(s)%lc)) then
         line%lc = styles(s)%lc
         line%palette = styles(s)%palette
      endif
      if (allocated(styles(s)%lw)) line%lw = styles(s)%lw
      if (allocated(styles(s)%dt)) line%dt = styles(s)%dt
      if (allocated(styles(s)%ps)) line%ps = styles(s)%ps
      if (allocated(styles(s)%pt)) line%pt = styles(s)%pt
      if (allocated(styles(s)%pt_char)) line%pt_char = styles(s)%pt_char
      if (allocated(styles(s)%pn)) line%pn = styles(s)%pn
      ! the style's point type when it has none: that of its `lt M`, else of the linetype `id` when predefined, else 1
      if (styles(s)%ptdef > 0_I4P) then
         line%ptdef = styles(s)%ptdef
      elseif (id >= 1_I4P .and. id <= 8_I4P) then
         line%ptdef = id
      else
         line%ptdef = 1_I4P
      endif
      return
   enddo
   if (id >= 1_I4P .and. id <= 8_I4P) line%ptdef = id
   ! gnuplot's special linetypes: black (-1), nodraw (-2), bgnd (-3)
   select case (id)
   case (-1_I4P)
      line%lc = special_color('black')
   case (-2_I4P)
      line%lc = special_color('nodraw')
   case (-3_I4P)
      line%lc = special_color('bgnd')
   case default
      line%lc = default_color(id, colors)
   endselect
   endsubroutine apply_line_style


   function columnhead_title(word, column) result(ok)
   !< Parse `columnhead`, `columnheader` or `columnhead(N)` (gnuplot `title columnhead`): `column` is N, or 0 for the
   !< column of the y field; false if `word` is none of them.
   character(len=*), intent(in)  :: word   !< Title word.
   integer(I4P),     intent(out) :: column !< Header column, 0 for the y one.
   logical                       :: ok     !< Well formed.
   integer(I4P)                  :: open   !< Opening parenthesis.
   integer(I4P)                  :: ios    !< Conversion status.

   column = 0_I4P
   open = index(word, '(', kind=I4P)
   if (open == 0_I4P) then
      ok = keyword(word, 'columnheader', 3_I4P)
      return
   endif
   ok = keyword(word(1:open - 1_I4P), 'columnheader', 3_I4P) .and. word(len(word):len(word)) == ')' .and. &
        len(word) > open + 1
   if (.not. ok) return
   ok = verify(word(open + 1_I4P:len(word) - 1), '0123456789') == 0
   if (ok) then
      read(word(open + 1_I4P:len(word) - 1), *, iostat=ios) column
      ok = ios == 0_I4P .and. column >= 1_I4P
   endif
   endfunction columnhead_title


   pure function function_drawable(with) result(yes)
   !< Whether the style `with` draws a function (FUNCTION_STYLES): not error bars, nor the filled and panel styles.
   character(len=*), intent(in) :: with !< Full style name.
   logical                      :: yes  !< Usable for functions.

   yes = is_word(with, 'lines points linespoints impulses steps fsteps histeps dots boxes filledcurves pm3d')
   endfunction function_drawable


   pure function colormap_index(self, name) result(k)
   !< Index of the colormap `name` (`set colormap new NAME`), 0 if none.
   class(script_state), intent(in) :: self !< Interpreter.
   character(len=*),     intent(in) :: name !< Colormap name.
   integer(I4P)                     :: k    !< Index.

   k = 0_I4P
   if (allocated(self%colormap_names)) k = findloc_name(self%colormap_names, name)
   endfunction colormap_index


   pure function plain_data_format(format) result(plain)
   !< Whether the data `format` of a using spec is blank separated numeric scanf conversions (`%lf %lf`):
   !< the default reading (a skipped column, `%*lf`, is not).
   character(len=*), intent(in) :: format !< Format.
   logical                      :: plain  !< Plain conversions.
   integer(I4P)                 :: k      !< Character counter.
   integer(I4P)                 :: e      !< Conversion end.

   plain = len_trim(format) > 0
   k = 1_I4P
   do while (plain .and. k <= len_trim(format, kind=I4P))
      if (format(k:k) == ' ' .or. format(k:k) == achar(9)) then
         k = k + 1_I4P
         cycle
      endif
      e = k
      do while (e <= len_trim(format, kind=I4P))
         if (format(e:e) == ' ' .or. format(e:e) == achar(9)) exit
         e = e + 1_I4P
      enddo
      plain = is_word(format(k:e - 1_I4P), '%lf %f %le %e %lg %g')
      k = e
   enddo
   endfunction plain_data_format


   pure function findloc_name(names, name) result(k)
   !< Index of `name` among `names`, 0 if absent (a loop: nvfortran 26.9 refuses findloc on some arrays). `names` is
   !< not allocatable: with a `character(len=*), allocatable` array dummy here, nvfortran 26.9 -O2 miscompiled the
   !< internal procedures of annotation_option (set label|arrow|object positions read wrong, bug 24).
   character(len=*), intent(in) :: names(:) !< Names.
   character(len=*), intent(in) :: name     !< Name.
   integer(I4P)                 :: k        !< Index.
   integer(I4P)                 :: j        !< Counter.

   k = 0_I4P
   do j = 1_I4P, size(names, kind=I4P)
      if (trim(names(j)) == name) then
         k = j
         return
      endif
   enddo
   endfunction findloc_name


   pure function in_wedge(t, tmin, tmax) result(inside)
   !< Whether the angle `t` [deg] lies in the wedge from `tmin` to `tmax` [deg] (gnuplot's in_theta_wedge).
   real(R8P), intent(in) :: t      !< Angle.
   real(R8P), intent(in) :: tmin   !< Wedge start.
   real(R8P), intent(in) :: tmax   !< Wedge end.
   logical               :: inside !< Within.

   inside = .true.
   if (tmax - tmin >= 360.0_R8P) return
   if (tmin >= 0.0_R8P .and. tmax <= 360.0_R8P) then
      inside = tmin <= t .and. t <= tmax
      return
   endif
   if (tmin < 0.0_R8P .and. (t < tmax .or. t > tmin + 360.0_R8P)) return
   if (tmax > 360.0_R8P .and. (t > tmin .or. t < tmax - 360.0_R8P)) return
   inside = .false.
   endfunction in_wedge


   pure function is_item_option(word) result(is)
   !< Whether `word` is a plot item option: it ends a function expression.
   character(len=*), intent(in) :: word !< Word.
   logical                      :: is   !< Item option.

   is = keyword(word, 'using', 1_I4P) .or. keyword(word, 'index', 1_I4P) .or. keyword(word, 'every', 2_I4P) .or. &
        keyword(word, 'with', 1_I4P) .or. keyword(word, 'title', 1_I4P) .or. keyword(word, 'notitle', 3_I4P) .or. &
        keyword(word, 'axes', 2_I4P) .or. keyword(word, 'smooth', 1_I4P) .or. word == 'ls' .or. &
        keyword(word, 'linestyle', 5_I4P) .or. is_line_option(word) .or. word == 'format' .or. word == 'fs' .or. &
        word == 'fill' .or. word == 'nocontours' .or. word == 'nosurface' .or. word == 'nogrid' .or. word == 'mask' .or. &
        keyword(word, 'fillstyle', 5_I4P) .or. keyword(word, 'matrix', 3_I4P) .or. keyword(word, 'whiskerbars', 7_I4P) &
        .or. word == 'bins' .or. index(word, 'bins=') == 1 .or. word == 'noenhanced' .or. word == 'enhanced' .or. &
        word == 'sharpen' .or. word == 'volatile' .or. keyword(word, 'noautoscale', 6_I4P) .or. word == '__uncounted' .or. &
        word == 'convexhull' &
        .or. word == 'concavehull' .or. word == 'delaunay' .or. word == 'fc' .or. keyword(word, 'fillcolor', 5_I4P)
   endfunction is_item_option


   pure function is_line_option(word) result(is)
   !< Whether `word` names a line property: `lc`, `lt`, `lw`, `dt`, `ps`, `pt` or their long forms.
   character(len=*), intent(in) :: word !< Option word.
   logical                      :: is   !< Line property.

   is = word == 'lc' .or. keyword(word, 'linecolor', 5_I4P) .or. word == 'lt' .or. keyword(word, 'linetype', 5_I4P) &
        .or. word == 'lw' .or. keyword(word, 'linewidth', 5_I4P) .or. word == 'dt' .or. keyword(word, 'dashtype', 5_I4P) &
        .or. word == 'ps' .or. keyword(word, 'pointsize', 6_I4P) .or. word == 'pt' .or. keyword(word, 'pointtype', 6_I4P) &
        .or. word == 'pi' .or. keyword(word, 'pointinterval', 6_I4P) .or. word == 'pn' &
        .or. keyword(word, 'pointnumber', 6_I4P)
   endfunction is_line_option


   pure function special_color(word) result(color)
   !< SVG color of gnuplot's special linetypes: `black`, `nodraw` (nothing drawn), `bgnd` (the background, white).
   character(len=*), intent(in)  :: word  !< Special name.
   character(len=:), allocatable :: color !< SVG color.

   select case (word)
   case ('nodraw')
      color = 'none'
   case ('bgnd', 'background')
      color = '#ffffff'
   case default
      color = '#000000'
   endselect
   endfunction special_color


   pure function argb_color(v) result(color)
   !< The SVG color of gnuplot's number 0xAARRGGBB: `#rrggbb`, or `#rrggbbaa` with the opacity 255 - AA (AA the
   !< transparency, 0 opaque).
   real(R8P), intent(in)         :: v     !< Color number.
   character(len=:), allocatable :: color !< SVG color.
   character(len=*), parameter   :: HEX = '0123456789abcdef' !< Digits.
   integer(I8P)                  :: code  !< RGB, then opacity.
   integer(I4P)                  :: d     !< Digit counter.
   integer(I4P)                  :: digit !< A digit.

   color = '#000000'
   if (.not. ieee_is_finite(v)) return
   code = iand(int(v, I8P), int(z'FFFFFF', I8P))
   do d = 5_I4P, 0_I4P, -1_I4P
      digit = int(iand(ishft(code, -4_I4P * d), 15_I8P), I4P)
      color(7 - d:7 - d) = HEX(digit + 1:digit + 1)
   enddo
   code = 255_I8P - iand(ishft(int(v, I8P), -24_I4P), 255_I8P)
   if (code < 255_I8P) color = color//HEX(code / 16_I8P + 1_I8P:code / 16_I8P + 1_I8P)// &
                               HEX(mod(code, 16_I8P) + 1_I8P:mod(code, 16_I8P) + 1_I8P)
   endfunction argb_color


   function line_option(tokens, i, line, iostat, iomsg, colors, symbols, host, dash_patterns) result(ok)
   !< Parse the line property at `tokens(i)` and its value into `line`, leaving `i` on the value's last token:
   !< `lc [rgb] "color"`, `lc N`, `lc [rgb] variable` (the color column marker), `lc palette [z|cb V|frac F]` (markers,
   !< the value in `line%palette`), `lt N` (linetype color N), `lw W`,
   !< `dt N`, `ps S`, `pt N`.
   type(token_object),            intent(in)    :: tokens(:) !< Tokens.
   integer(I4P),                  intent(inout) :: i         !< Token counter.
   type(line_style_object),       intent(inout) :: line      !< Line properties.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   character(len=9),              intent(in), optional :: colors(:) !< Active linetype colors (`set colorsequence`).
   type(symbols_object),          intent(in), optional :: symbols   !< User variables: `lc i`, `lw w`.
   class(expression_host), intent(inout), optional :: host !< Interpreter running the expressions (function blocks).
   type(dash_table),       intent(inout), optional :: dash_patterns !< The figure's custom dash patterns (`dt "-."`).
   logical                                      :: ok        !< Success.
   character(len=:), allocatable                :: word      !< Property word.
   integer(I4P)                                 :: number    !< Integer value.
   real(R8P)                                    :: value     !< Real value.
   logical                                      :: rgb       !< `lc rgb`.

   word = tokens(i)%text
   iostat = 0_I4P
   iomsg = ''
   ok = .true.
   ! `lt rgb COLOR` (and `lt palette`): gnuplot's line color given after lt
   if (word == 'lt' .or. keyword(word, 'linetype', 5_I4P)) then
      if (i < size(tokens, kind=I4P)) then
         if (tokens(i + 1_I4P)%kind == TOKEN_WORD .and. (keyword(tokens(i + 1_I4P)%text, 'rgbcolor', 3_I4P) .or. &
                                                        keyword(tokens(i + 1_I4P)%text, 'palette', 3_I4P))) word = 'lc'
      endif
   endif
   if (word == 'lc' .or. keyword(word, 'linecolor', 5_I4P)) then
      i = i + 1_I4P
      rgb = .false.
      if (i <= size(tokens, kind=I4P)) then
         if (tokens(i)%kind == TOKEN_WORD .and. keyword(tokens(i)%text, 'rgbcolor', 3_I4P)) then
            i = i + 1_I4P
            rgb = .true.
         endif
      endif
      if (i > size(tokens, kind=I4P)) then
         call fail('lc needs a color', iostat, iomsg)
         ok = .false.
      elseif (tokens(i)%kind == TOKEN_WORD .and. keyword(tokens(i)%text, 'variable', 3_I4P)) then
         ! the colors from the last using column: linetype numbers, or 24-bit RGB with rgb (gnuplot)
         line%lc = trim(merge(LC_RGB_VARIABLE, LC_VARIABLE, rgb))
      elseif (tokens(i)%kind == TOKEN_WORD .and. keyword(tokens(i)%text, 'palette', 3_I4P) .and. .not. rgb) then
         ! the palette: by the last using column (z, the default), a color axis value (cb V) or a fraction (frac F)
         line%lc = trim(LC_PALETTE_Z)
         if (i < size(tokens, kind=I4P)) then
            if (tokens(i + 1_I4P)%kind == TOKEN_WORD) then
               select case (tokens(i + 1_I4P)%text)
               case ('z')
                  i = i + 1_I4P
               case ('cb')
                  i = i + 1_I4P
                  ok = next_real(tokens, i, line%palette, iostat, iomsg, symbols, host=host)
                  line%lc = trim(LC_PALETTE_CB)
               case ('frac')
                  i = i + 1_I4P
                  ok = next_real(tokens, i, line%palette, iostat, iomsg, symbols, host=host)
                  if (ok .and. (line%palette < 0.0_R8P .or. line%palette > 1.0_R8P)) then
                     call fail('lc palette frac needs a fraction from 0 to 1', iostat, iomsg)
                     ok = .false.
                  endif
                  line%lc = trim(LC_PALETTE_FRAC)
               case default
                  ! a named colormap (gnuplot `set colormap new NAME`): z colored by it
                  if (.not. (is_item_option(tokens(i + 1_I4P)%text) .or. &
                             is_line_option(tokens(i + 1_I4P)%text))) then
                     i = i + 1_I4P
                     line%colormap = tokens(i)%text
                  endif
               endselect
            endif
         endif
      elseif (tokens(i)%kind == TOKEN_STRING) then
         line%lc = tokens(i)%text
      elseif (tokens(i)%kind == TOKEN_WORD .and. is_word(tokens(i)%text, 'bgnd background nodraw black')) then
         line%lc = special_color(tokens(i)%text)
      elseif (rgb) then
         ! `lc rgb 0xAARRGGBB`: a number (an expression), the color itself, as gnuplot (colornames)
         block
            real(R8P) :: v !< Color number.

            i = i - 1_I4P
            ok = next_real(tokens, i, v, iostat, iomsg, symbols, host=host)
            if (ok) line%lc = argb_color(v)
         endblock
      else
         i = i - 1_I4P
         ok = next_integer(tokens, i, number, iostat, iomsg, symbols, host=host)
         if (ok) line%lc = default_color(number, colors)
      endif
   elseif (word == 'lt' .or. keyword(word, 'linetype', 5_I4P)) then
      ! gnuplot's special linetypes: black (-1), nodraw (-2), bgnd (-3)
      if (i < size(tokens, kind=I4P)) then
         if (tokens(i + 1_I4P)%kind == TOKEN_WORD .and. is_word(tokens(i + 1_I4P)%text, 'bgnd background nodraw black')) then
            i = i + 1_I4P
            line%lc = special_color(tokens(i)%text)
            return
         endif
      endif
      ok = next_integer(tokens, i, number, iostat, iomsg, symbols, host=host)
      if (ok) then
         ! the special linetypes are solid: no dashes of the item's default linetype (gnuplot)
         if (number < 0_I4P .and. number >= -3_I4P) line%dt = 1_I4P
         select case (number)
         case (-1_I4P)
            line%lc = special_color('black')
         case (-2_I4P)
            line%lc = special_color('nodraw')
         case (-3_I4P)
            line%lc = special_color('bgnd')
         case default
            line%lc = default_color(number, colors)
            ! gnuplot's eight predefined linetypes carry point types 1..8; a higher one keeps the item's own
            if (number >= 1_I4P .and. number <= 8_I4P) line%ptdef = number
         endselect
      endif
   elseif (word == 'lw' .or. keyword(word, 'linewidth', 5_I4P)) then
      ok = next_real(tokens, i, value, iostat, iomsg, symbols, host=host)
      if (ok) line%lw = value
   elseif (word == 'dt' .or. keyword(word, 'dashtype', 5_I4P)) then
      ! a number, a dash string (`dt "-."`, or a string variable, `dt new`) or the lengths (`dt (50,6,2,6)`)
      block
         character(len=:), allocatable :: spec    !< Custom pattern.
         character(len=:), allocatable :: message !< Not a string.
         integer(I4P)                  :: status  !< String status.
         logical                       :: is_string !< A string.

         spec = ''
         if (i < size(tokens, kind=I4P)) then
            if (tokens(i + 1_I4P)%kind == TOKEN_STRING) then
               spec = tokens(i + 1_I4P)%text
               if (len(spec) == 0) spec = ' '
            elseif (tokens(i + 1_I4P)%kind == TOKEN_WORD .and. tokens(i + 1_I4P)%text(1:1) == '(') then
               spec = tokens(i + 1_I4P)%text
            elseif (tokens(i + 1_I4P)%kind == TOKEN_WORD .and. present(symbols)) then
               call symbols%text_of(tokens(i + 1_I4P)%text, spec, is_string, status, message, host=host)
               if (status /= 0_I4P .or. .not. is_string) spec = ''
               if (status == 0_I4P .and. is_string .and. len(spec) == 0) spec = ' '
            endif
         endif
         if (i < size(tokens, kind=I4P) .and. len(spec) == 0) then
            ! gnuplot's `dt solid`: dash type 1
            if (tokens(i + 1_I4P)%kind == TOKEN_WORD .and. tokens(i + 1_I4P)%text == 'solid') then
               i = i + 1_I4P
               line%dt = 1_I4P
               ok = .true.
               return
            endif
         endif
         if (len(spec) > 0) then
            i = i + 1_I4P
            ok = present(dash_patterns)
            if (ok) line%dt = dash_patterns%add(spec, ok)
            if (.not. ok) call fail('dt: a dash pattern of . - _ and blanks, or (solid, empty, ...) lengths, is '// &
                                    'expected, found "'//tokens(i)%text//'"', iostat, iomsg)
         else
            ok = next_integer(tokens, i, number, iostat, iomsg, symbols, host=host)
            if (ok) line%dt = number
         endif
      endblock
   elseif (word == 'pi' .or. keyword(word, 'pointinterval', 6_I4P)) then
      ! a point every |N|, a negative N with the line blanked under the points (gnuplot)
      ok = next_integer(tokens, i, number, iostat, iomsg, symbols, host=host)
      if (ok .and. number == 0_I4P) then
         call fail('pointinterval: N not 0 is expected', iostat, iomsg)
         ok = .false.
      endif
      if (ok) line%pi = number
   elseif (word == 'pn' .or. keyword(word, 'pointnumber', 6_I4P)) then
      ! about N points evenly spread (the negative N's line gap not drawn), as gnuplot
      ok = next_integer(tokens, i, number, iostat, iomsg, symbols, host=host)
      if (ok) line%pn = abs(number)
   elseif ((word == 'pt' .or. keyword(word, 'pointtype', 6_I4P)) .and. string_next()) then
      ! gnuplot `pt "c"`: the first character of the string as the point
      i = i + 1_I4P
      line%pt_char = first_character(tokens(i)%text)
      ok = .true.
   elseif (word == 'pt' .or. keyword(word, 'pointtype', 6_I4P)) then
      ok = next_integer(tokens, i, number, iostat, iomsg, symbols, host=host)
      if (ok .and. number < 0_I4P) then
         call fail('pt needs a point type >= 0, not '//int_str(int(number, I8P)), iostat, iomsg)
         ok = .false.
      endif
      if (ok) line%pt = number
   else
      ok = next_real(tokens, i, value, iostat, iomsg, symbols, host=host)
      if (ok) line%ps = value
   endif
   contains
      function string_next() result(yes)
      !< Whether the token after `i` is a quoted string.
      logical :: yes !< A string follows.

      yes = .false.
      if (i < size(tokens, kind=I4P)) yes = tokens(i + 1_I4P)%kind == TOKEN_STRING
      endfunction string_next

      pure function first_character(text) result(c)
      !< The first character of `text`, UTF-8 (1 to 4 bytes); empty for an empty text.
      character(len=*), intent(in)  :: text !< Text.
      character(len=:), allocatable :: c    !< First character.
      integer(I4P)                  :: b    !< Its first byte.
      integer(I4P)                  :: n    !< Its bytes.

      c = ''
      if (len(text) == 0) return
      b = iachar(text(1:1))
      n = 1_I4P
      if (b >= 240) then
         n = 4_I4P
      elseif (b >= 224) then
         n = 3_I4P
      elseif (b >= 192) then
         n = 2_I4P
      endif
      c = text(1:min(n, len(text, kind=I4P)))
      endfunction first_character
   endfunction line_option


   pure subroutine matrix_every(z, every, sub, cx, ry)
   !< The submatrix of `z(column, row)` gnuplot's `every` keeps: the columns as the points (point_incr, start_point,
   !< end_point), the rows as the blocks (block_incr, start_block, end_block), from 0; `cx`, `ry` their indices.
   real(R8P),              intent(in)  :: z(:,:)   !< Matrix.
   integer(I4P),           intent(in)  :: every(6) !< `every` fields, ends -1 for none.
   real(R8P), allocatable, intent(out) :: sub(:,:) !< Submatrix.
   real(R8P), allocatable, intent(out) :: cx(:)    !< Its column indices.
   real(R8P), allocatable, intent(out) :: ry(:)    !< Its row indices.
   integer(I4P), allocatable           :: cols(:)  !< Columns kept (from 1).
   integer(I4P), allocatable           :: rows(:)  !< Rows kept (from 1).
   integer(I4P)                        :: last     !< Last index.
   integer(I4P)                        :: k        !< Counter.

   last = size(z, 1, kind=I4P) - 1_I4P
   if (every(5) >= 0_I4P) last = min(last, every(5))
   cols = [(k + 1_I4P, k = every(3), last, max(1_I4P, every(1)))]
   last = size(z, 2, kind=I4P) - 1_I4P
   if (every(6) >= 0_I4P) last = min(last, every(6))
   rows = [(k + 1_I4P, k = every(4), last, max(1_I4P, every(2)))]
   sub = z(cols, rows)
   cx = real(cols - 1_I4P, R8P)
   ry = real(rows - 1_I4P, R8P)
   endsubroutine matrix_every


   subroutine parse_every(spec, every, iostat, iomsg, symbols, host)
   !< gnuplot `every point_incr:block_incr:start_point:start_block:end_point:end_block`; empty or missing fields keep
   !< their defaults (1, 1, 0, 0, no end, no end); with `symbols` a field may be an expression, `every ::j:0:j:0`.
   character(len=*),              intent(in)           :: spec     !< Specification.
   integer(I4P),                  intent(out)          :: every(6) !< Fields, ends -1 for none.
   integer(I4P),                  intent(out)          :: iostat   !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg    !< Error message.
   type(symbols_object),          intent(in), optional :: symbols  !< User variables and functions.
   class(expression_host), intent(inout), optional :: host !< Interpreter running the expressions (function blocks).
   integer(I4P)                                        :: start    !< Field start.
   integer(I4P)                                        :: colon    !< Field end.
   integer(I4P)                                        :: f        !< Field counter.
   logical                                             :: ok       !< Field valid.
   real(R8P)                                           :: v        !< Field value.

   iostat = 0_I4P
   iomsg = ''
   every = [1_I4P, 1_I4P, 0_I4P, 0_I4P, -1_I4P, -1_I4P]
   ok = verify(spec, '0123456789:') == 0
   if (.not. ok .and. present(symbols)) then
      ! expressions in the fields: each evaluated now
      ok = .true.
      start = 1_I4P
      f = 0_I4P
      do while (ok .and. start <= len(spec) + 1)
         f = f + 1_I4P
         colon = index(spec(start:), ':', kind=I4P)
         if (colon == 0_I4P) then
            colon = len(spec, kind=I4P) + 1_I4P
         else
            colon = start + colon - 1_I4P
         endif
         ok = f <= 6_I4P
         if (ok .and. len_trim(spec(start:colon - 1_I4P)) > 0) then
            call symbols%constant(spec(start:colon - 1_I4P), v, iostat, iomsg, host=host)
            if (iostat /= 0_I4P) then
               iomsg = 'plot: every: '//iomsg
               return
            endif
            ok = v >= 0.0_R8P .and. v < 1.0e9_R8P
            if (ok) every(f) = int(v, I4P)
         endif
         start = colon + 1_I4P
      enddo
      if (ok) ok = every(1) > 0_I4P .and. every(2) > 0_I4P
      if (.not. ok) call fail('plot: every needs up to 6 non-negative integers separated by ":", positive increments '// &
                              '(point_incr:block_incr:start_point:start_block:end_point:end_block), not "'//spec//'"', &
                              iostat, iomsg)
      return
   endif
   start = 1_I4P
   f = 0_I4P
   do while (ok .and. start <= len(spec) + 1)
      f = f + 1_I4P
      colon = index(spec(start:), ':', kind=I4P)
      if (colon == 0_I4P) then
         colon = len(spec, kind=I4P) + 1_I4P
      else
         colon = start + colon - 1_I4P
      endif
      ok = f <= 6_I4P .and. colon - start < 10_I4P
      if (ok .and. colon > start) read(spec(start:colon - 1_I4P), *) every(f)
      start = colon + 1_I4P
   enddo
   if (ok) ok = every(1) > 0_I4P .and. every(2) > 0_I4P
   if (.not. ok) call fail('plot: every needs up to 6 non-negative integers separated by ":", positive increments '// &
                           '(point_incr:block_incr:start_point:start_block:end_point:end_block), not "'//spec//'"', &
                           iostat, iomsg)
   endsubroutine parse_every


   pure function first_columns(n) result(columns)
   !< The columns 1 to `n`.
   integer(I4P), intent(in) :: n          !< Columns.
   integer(I4P)             :: columns(n) !< Their numbers.
   integer(I4P)             :: k          !< Counter.

   columns = [(k, k = 1_I4P, n)]
   endfunction first_columns


   pure function plain_columns(columns) result(fields)
   !< `using` fields of plain columns.
   integer(I4P),            intent(in) :: columns(:)             !< Columns.
   type(expression_object)             :: fields(size(columns)) !< Fields.
   integer(I4P)                        :: f                      !< Counter.

   do f = 1_I4P, size(columns, kind=I4P)
      call fields(f)%set_column(columns(f))
   enddo
   endfunction plain_columns


   pure function sum_head(token) result(yes)
   !< Whether `token` ends with gnuplot's `sum`, its range next: `sum [i=1:n] term`, `2*sum [i=1:n] term`.
   type(token_object), intent(in) :: token !< Token.
   logical                        :: yes   !< A sum head.
   integer(I4P)                   :: n     !< Length.

   yes = .false.
   if (token%kind /= TOKEN_WORD) return
   n = len(token%text, kind=I4P)
   if (n < 3_I4P) return
   if (token%text(n - 2_I4P:n) /= 'sum') return
   yes = n == 3_I4P
   if (.not. yes) yes = scan(token%text(n - 3_I4P:n - 3_I4P), &
                             UNAME_CHARS//'$') == 0
   endfunction sum_head


   function expression_end(tokens, first) result(last)
   !< Last token of the expression starting at token `first`: tokens join where an operator lies between them (a word
   !< ending or starting with one of `.+-*/%?:<>=!&|`, or `eq`, `ne`), and a range glued to its left neighbour is a
   !< substring, `s[1:2]`: `"run".i.".dat"`, `'f' . i`, `sprintf("%d", n)`.
   type(token_object), intent(in) :: tokens(:) !< Tokens.
   integer(I4P),       intent(in) :: first     !< First token.
   integer(I4P)                   :: last      !< Last token.

   last = first
   do while (last < size(tokens, kind=I4P))
      if (.not. joined(tokens(last), tokens(last + 1_I4P))) exit
      last = last + 1_I4P
   enddo
   contains
      pure function joined(a, b) result(yes)
      !< Whether `b` continues the expression ending with `a`.
      type(token_object), intent(in) :: a   !< Left token.
      type(token_object), intent(in) :: b   !< Right token.
      logical                        :: yes !< Joined.
      character(len=*), parameter    :: OPERATORS = '.+-*/%?:<>=!&|^~' !< Operator characters.

      yes = .false.
      if (a%kind == TOKEN_COMMA .or. b%kind == TOKEN_COMMA) return
      if (b%kind == TOKEN_RANGE) then
         yes = b%first == a%last + 1_I4P
         return
      endif
      if (a%kind == TOKEN_WORD .and. len(a%text) > 0) then
         yes = scan(a%text(len(a%text):len(a%text)), OPERATORS) > 0 .or. a%text == 'eq' .or. a%text == 'ne'
         ! a number ending with its point (`4.`) ends there, the point is no `.` operator
         if (yes .and. a%text(len(a%text):len(a%text)) == '.' .and. len(a%text) > 1) then
            if (verify(a%text, '0123456789.') == 0) yes = .false.
         endif
      endif
      if (b%kind == TOKEN_WORD .and. len(b%text) > 0 .and. .not. yes) then
         yes = scan(b%text(1:1), OPERATORS) > 0 .or. b%text == 'eq' .or. b%text == 'ne'
      endif
      endfunction joined
   endfunction expression_end


   pure function expression_source(tokens) result(source)
   !< Expression text of `tokens`: quoted strings quoted again (escapes restored in double quotes), ranges bracketed.
   type(token_object), intent(in) :: tokens(:) !< Tokens.
   character(len=:), allocatable  :: source    !< Expression.
   integer(I4P)                   :: k         !< Token counter.
   integer(I4P)                   :: c         !< Character counter.

   source = ''
   do k = 1_I4P, size(tokens, kind=I4P)
      select case (tokens(k)%kind)
      case (TOKEN_STRING)
         if (tokens(k)%quote == "'") then
            source = source//" '"//tokens(k)%text//"'"
         else
            source = source//' "'
            do c = 1_I4P, len(tokens(k)%text, kind=I4P)
               select case (tokens(k)%text(c:c))
               case ('"', '\')
                  source = source//'\'//tokens(k)%text(c:c)
               case (achar(9))
                  source = source//'\t'
               case default
                  source = source//tokens(k)%text(c:c)
               endselect
            enddo
            source = source//'"'
         endif
      case (TOKEN_RANGE)
         source = source//'['//tokens(k)%text//']'
      case default
         source = source//' '//tokens(k)%text
      endselect
   enddo
   source = trim(adjustl(source))
   endfunction expression_source


   pure function valid_axes(names) result(ok)
   !< Whether `names` concatenates supported axis names: x, y, y2, cb, x2.
   character(len=*), intent(in)  :: names !< Axis names.
   logical                       :: ok    !< Supported.
   character(len=:), allocatable :: bad   !< Unsupported rest.
   logical                       :: named(5) !< x, y, y2, cb, x2 named.

   named = .false.
   call axes_names(names, named(1), named(2), named(3), bad, cb=named(4), x2=named(5))
   ok = len(names) > 0 .and. len(bad) == 0
   endfunction valid_axes


   subroutine sharpened(func, x, y, sx, sy, host)
   !< gnuplot 6.0's sharpen filter: the samples `x`, `y` of `func` with the truncated extrema added, found by a
   !< golden section search between the neighbours of a sample lower (higher) than the two on each side where the
   !< 5-term Savitzky-Golay second derivative two samples away is negative (positive), as gnuplot (filters.c).
   type(expression_object), intent(inout)            :: func  !< Function.
   real(R8P),               intent(in)               :: x(:)  !< Sample abscissae.
   real(R8P),               intent(in)               :: y(:)  !< Sample values.
   real(R8P), allocatable,  intent(out)              :: sx(:) !< Abscissae, ascending.
   real(R8P), allocatable,  intent(out)              :: sy(:) !< Values.
   class(expression_host), intent(inout), optional :: host !< Interpreter running the expressions (function blocks).
   real(R8P), parameter                              :: BIG = 1.0e300_R8P !< gnuplot's VERYLARGE stand-in.
   real(R8P), allocatable                            :: p(:)  !< Values for the search: infinities large, other
                                                              !< undefined values 0.
   logical,   allocatable                            :: undefined(:) !< Undefined samples.
   real(R8P)                                         :: hx    !< Extremum abscissa.
   real(R8P)                                         :: hy    !< Extremum value.
   real(R8P)                                         :: t     !< Swap buffer.
   integer(I4P)                                      :: n     !< Samples.
   integer(I4P)                                      :: i     !< Sample counter.
   integer(I4P)                                      :: k     !< Sort counter.
   integer(I4P)                                      :: pass  !< 1 minima, 2 maxima.

   sx = x
   sy = y
   n = size(x, kind=I4P)
   if (n < 9_I4P) return
   p = y
   allocate(undefined(n))
   undefined = .not. ieee_is_finite(y)
   do i = 1_I4P, n
      if (ieee_is_nan(y(i))) then
         p(i) = 0.0_R8P
      elseif (.not. ieee_is_finite(y(i))) then
         p(i) = sign(BIG, y(i))
         undefined(i) = .false.
      endif
   enddo
   do pass = 1_I4P, 2_I4P
      do i = 5_I4P, n - 4_I4P
         if (pass == 1_I4P) then
            if (.not. (fpp(i - 2_I4P) < 0.0_R8P .or. fpp(i + 2_I4P) < 0.0_R8P)) cycle
            if (.not. (p(i) <= p(i - 1_I4P) .and. p(i) <= p(i + 1_I4P) .and. p(i) <= p(i - 2_I4P) .and. &
                       p(i) <= p(i + 2_I4P))) cycle
         else
            if (any(undefined(i - 1_I4P:i + 1_I4P))) cycle
            if (.not. (fpp(i - 2_I4P) > 0.0_R8P .or. fpp(i + 2_I4P) > 0.0_R8P)) cycle
            if (.not. (p(i) >= p(i - 1_I4P) .and. p(i) >= p(i + 1_I4P) .and. p(i) >= p(i - 2_I4P) .and. &
                       p(i) >= p(i + 2_I4P))) cycle
         endif
         hx = x(i)
         hy = p(i)
         call golden(pass == 2_I4P, x(i - 1_I4P), x(i + 1_I4P), hx, hy, host)
         sx = [sx, hx]
         sy = [sy, hy]
      enddo
   enddo
   ! in order
   do i = 2_I4P, size(sx, kind=I4P)
      k = i
      do while (k > 1_I4P)
         if (sx(k - 1_I4P) <= sx(k)) exit
         t = sx(k)
         sx(k) = sx(k - 1_I4P)
         sx(k - 1_I4P) = t
         t = sy(k)
         sy(k) = sy(k - 1_I4P)
         sy(k - 1_I4P) = t
         k = k - 1_I4P
      enddo
   enddo
   contains
      function fpp(c) result(d)
      !< Second derivative at sample `c` (5-term Savitzky-Golay, not normalized), 0 at an undefined sample.
      integer(I4P), intent(in) :: c !< Centre sample.
      real(R8P)                :: d !< Second derivative.

      d = 0.0_R8P
      if (undefined(c)) return
      d = (2.0_R8P * p(c - 2_I4P) - p(c - 1_I4P) - 2.0_R8P * p(c) - p(c + 1_I4P) + 2.0_R8P * p(c + 2_I4P)) / 7.0_R8P
      endfunction fpp

      subroutine golden(maximize, xlow, xhigh, xhit, yhit, host)
      !< Golden section search of the minimum (maximum) of `func` in [xlow, xhigh] from `xhit`, as gnuplot's
      !< bisect_hit; `host` an argument (nvfortran 26.9 misreads host optional dummies in internal procedures).
      logical,   intent(in)    :: maximize !< Search a maximum.
      real(R8P), intent(in)    :: xlow     !< Interval start.
      real(R8P), intent(in)    :: xhigh    !< Interval end.
      real(R8P), intent(inout) :: xhit     !< Start, then the extremum abscissa.
      real(R8P), intent(inout) :: yhit     !< Its value.
      class(expression_host), intent(inout), optional :: host !< Interpreter running `func`.
      real(R8P), parameter     :: PHIM1 = 0.618034_R8P !< gnuplot's golden ratio - 1.
      real(R8P), parameter     :: EPSILON = 1.0e-14_R8P !< Relative tolerance.
      real(R8P)                :: x0, x1, x2, x3 !< Bracket.
      real(R8P)                :: f1, f2         !< Values at x1, x2.
      logical                  :: left           !< Move the bracket right.
      integer(I4P)             :: it             !< Iteration guard.

      x0 = xlow
      x3 = xhigh
      if (abs(xhigh - xhit) > abs(xhit - xlow)) then
         x1 = xhit
         x2 = xhit + (1.0_R8P - PHIM1) * (xhigh - xhit)
      else
         x2 = xhit
         x1 = xhit - (1.0_R8P - PHIM1) * (xhit - xlow)
      endif
      f1 = func%value_at(x1, host=host)
      f2 = func%value_at(x2, host=host)
      it = 0_I4P
      do while (abs(x3 - x0) > EPSILON * (abs(x1) + abs(x2)) .and. it < 500_I4P)
         it = it + 1_I4P
         if (maximize) then
            left = f2 > f1
         else
            left = f2 < f1
         endif
         if (left) then
            x0 = x1
            x1 = x2
            x2 = PHIM1 * x2 + (1.0_R8P - PHIM1) * x3
            f1 = f2
            f2 = func%value_at(x2, host=host)
         else
            x3 = x2
            x2 = x1
            x1 = PHIM1 * x1 + (1.0_R8P - PHIM1) * x0
            f2 = f1
            f1 = func%value_at(x1, host=host)
         endif
         if (abs(x1) + abs(x2) < EPSILON) exit
      enddo
      ! as gnuplot: the better of the last two
      if (maximize .eqv. (f1 > f2)) then
         xhit = x1
         yhit = f1
      else
         xhit = x2
         yhit = f2
      endif
      endsubroutine golden
   endsubroutine sharpened


   subroutine above_below_base(curve, base, band)
   !< gnuplot's `filledcurves above|below` without y=V nor a band: above or below y = 0; with an axis (`above x1`)
   !< the words are dropped, the curve filled to the axis (gnuplot 6.0 ignores them there).
   character(len=:), allocatable, intent(inout) :: curve !< Curve words.
   real(R8P),        allocatable, intent(inout) :: base  !< Base line.
   logical,                       intent(in)    :: band  !< A band x:y1:y2.
   character(len=:), allocatable                :: rest  !< Words not read.
   character(len=:), allocatable                :: word  !< Current word.
   character(len=:), allocatable                :: kept  !< Curve words kept.
   integer(I4P)                                 :: b     !< Blank after the word.
   logical                                      :: axis  !< An axis word.
   logical                                      :: side  !< `above` or `below`.

   if (.not. allocated(curve)) return
   axis = .false.
   side = .false.
   rest = trim(adjustl(curve))
   do while (len(rest) > 0)
      b = index(rest, ' ', kind=I4P)
      if (b == 0_I4P) b = len(rest, kind=I4P) + 1_I4P
      word = rest(1:b - 1_I4P)
      rest = trim(adjustl(rest(min(b, len(rest, kind=I4P) + 1_I4P):)))
      if (is_word(word, 'x1 x2 y1 y2 y')) axis = .true.
      if (is_word(word, 'above below')) side = .true.
      if (index(word, '=') > 0) return
   enddo
   if (.not. side) return
   if (axis) then
      kept = ''
      rest = trim(adjustl(curve))
      do while (len(rest) > 0)
         b = index(rest, ' ', kind=I4P)
         if (b == 0_I4P) b = len(rest, kind=I4P) + 1_I4P
         word = rest(1:b - 1_I4P)
         rest = trim(adjustl(rest(min(b, len(rest, kind=I4P) + 1_I4P):)))
         if (.not. is_word(word, 'above below')) kept = kept//' '//word
      enddo
      curve = kept
   elseif (.not. band .and. .not. allocated(base)) then
      allocate(base, source=0.0_R8P)
   endif
   endsubroutine above_below_base


   subroutine filled_options(text, curve, base, bad)
   !< The filledcurves options of `text` (words blank separated, `xy=X,Y` one word) as a plot item reads them: the
   !< curve words (`closed`, `x1`, `x2`, `above`, `below`, `y1`, `y2`, `y`, `x=V`, `xy=X,Y`) in `curve`, `y=V` (`y1=`,
   !< `y2=`) the `base`; `bad` names the problem, empty if none.
   character(len=*),              intent(in)    :: text  !< Options.
   character(len=:), allocatable, intent(inout) :: curve !< Curve words.
   real(R8P),        allocatable, intent(inout) :: base  !< Base line.
   character(len=:), allocatable, intent(out)   :: bad   !< Problem, empty if none.
   character(len=:), allocatable                :: rest  !< Words not read.
   character(len=:), allocatable                :: word  !< Current word.
   integer(I4P)                                 :: b     !< Blank after the word.
   real(R8P)                                    :: v     !< Number.

   bad = ''
   if (.not. allocated(curve)) curve = ''
   rest = trim(adjustl(text))
   do while (len(rest) > 0)
      b = index(rest, ' ', kind=I4P)
      if (b == 0_I4P) b = len(rest, kind=I4P) + 1_I4P
      word = rest(1:b - 1_I4P)
      rest = trim(adjustl(rest(min(b, len(rest, kind=I4P) + 1_I4P):)))
      if (is_word(word, 'closed x1 x2 above below y1 y2 y')) then
         curve = curve//' '//word
      elseif (index(word, 'x=') == 1 .or. index(word, 'x1=') == 1 .or. index(word, 'x2=') == 1) then
         if (.not. to_number(word(index(word, '=') + 1:), v)) then
            bad = word(1:index(word, '='))//'V needs a number, found "'//word//'"'
            return
         endif
         curve = curve//' '//word
      elseif (index(word, 'y=') == 1 .or. index(word, 'y1=') == 1 .or. index(word, 'y2=') == 1) then
         if (.not. to_number(word(index(word, '=') + 1:), v)) then
            bad = 'y=V needs a number, found "'//word//'"'
            return
         endif
         if (allocated(base)) deallocate(base)
         allocate(base, source=v)
      elseif (index(word, 'xy=') == 1 .and. index(word, ',') > 0) then
         curve = curve//' '//word
      else
         bad = 'unsupported option "'//word//'"'
         return
      endif
   enddo
   endsubroutine filled_options


   function read_whole(file, text) result(ok)
   !< The whole content of `file`, `ok` false if it cannot be read.
   character(len=*),              intent(in)  :: file !< File name.
   character(len=:), allocatable, intent(out) :: text !< Content.
   logical                                    :: ok   !< Read.
   integer(I4P)                               :: unit !< File unit.
   integer(I4P)                               :: bytes !< Size [bytes].
   integer(I4P)                               :: status !< I/O status.

   text = ''
   open(newunit=unit, file=file, access='stream', form='unformatted', action='read', status='old', iostat=status)
   ok = status == 0_I4P
   if (.not. ok) return
   inquire(unit=unit, size=bytes)
   allocate(character(len=max(0_I4P, bytes)) :: text)
   if (bytes > 0_I4P) read(unit, iostat=status) text
   close(unit)
   ok = status == 0_I4P
   endfunction read_whole


   function to_number(word, value) result(ok)
   !< Parse a number; false if malformed or beyond the real range.
   character(len=*), intent(in)  :: word   !< Text.
   real(R8P),        intent(out) :: value  !< Number.
   logical                       :: ok     !< Success.

   value = 0.0_R8P
   ok = verify(word, '0123456789+-.eEdD') == 0 .and. scan(word, '0123456789') > 0
   if (.not. ok) return
   call real_from_decimal(word, value, ok)
   endfunction to_number


   function vgrid_index(self, name) result(k)
   !< The voxel grid named `name` (`$grid`), 0 if none.
   class(script_state), intent(in) :: self !< Interpreter.
   character(len=*),     intent(in) :: name !< Name.
   integer(I4P)                     :: k    !< Index.
   integer(I4P)                     :: j    !< Counter.

   k = 0_I4P
   if (.not. allocated(self%vgrids)) return
   do j = 1_I4P, size(self%vgrids, kind=I4P)
      if (self%vgrids(j)%name == name) k = j
   enddo
   endfunction vgrid_index


   subroutine vgrid_ranges(self, iostat, iomsg)
   !< The active grid's ranges (gnuplot's check_grid_ranges): those set by `set vxrange`..., else the fixed x, y, z
   !< ranges of the plot now; an error without either. Then its spacing.
   class(script_state),          intent(inout) :: self   !< Interpreter.
   integer(I4P),                  intent(out)   :: iostat !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg  !< Error message.
   integer(I4P)                                 :: a      !< Axis.

   iostat = 0_I4P
   if (self%vgrid_active < 1_I4P) then
      call fail('vgrid must be set before use', iostat, iomsg)
      return
   endif
   associate(g => self%vgrids(self%vgrid_active), panel => self%figure%panels(self%figure%current))
      do a = 1_I4P, 3_I4P
         if (g%ranged(a)) cycle
         select case (a)
         case (1_I4P)
            if (panel%xaxis%min_fixed .and. panel%xaxis%max_fixed) then
               g%lo(a) = panel%xaxis%min_user
               g%hi(a) = panel%xaxis%max_user
               g%ranged(a) = .true.
            endif
         case (2_I4P)
            if (panel%yaxis%min_fixed .and. panel%yaxis%max_fixed) then
               g%lo(a) = panel%yaxis%min_user
               g%hi(a) = panel%yaxis%max_user
               g%ranged(a) = .true.
            endif
         case default
            if (panel%zaxis%min_fixed .and. panel%zaxis%max_fixed) then
               g%lo(a) = panel%zaxis%min_user
               g%hi(a) = panel%zaxis%max_user
               g%ranged(a) = .true.
            endif
         endselect
         if (.not. g%ranged(a)) then
            call fail('grid limits must be set before use', iostat, iomsg)
            return
         endif
      enddo
      call g%spacing
   endassociate
   endsubroutine vgrid_ranges


   pure function split_top(text, separator) result(parts)
   !< `text` split at the `separator` characters outside parentheses, brackets and quotes.
   character(len=*), intent(in)  :: text      !< Text.
   character(len=1), intent(in)  :: separator !< Separator.
   character(len=:), allocatable :: parts(:)  !< Parts.
   integer(I4P)                  :: k, depth, start, n, w !< Counters.
   character(len=1)              :: quote     !< Open quote.
   integer(I4P), allocatable     :: cuts(:)   !< Separator positions.

   allocate(cuts(len(text) + 1))
   n = 0_I4P
   depth = 0_I4P
   quote = ' '
   do k = 1_I4P, len(text, kind=I4P)
      if (quote /= ' ') then
         if (text(k:k) == quote) quote = ' '
         cycle
      endif
      select case (text(k:k))
      case ('"', "'")
         quote = text(k:k)
      case ('(', '[', '{')
         depth = depth + 1_I4P
      case (')', ']', '}')
         depth = depth - 1_I4P
      case default
         if (text(k:k) == separator .and. depth == 0_I4P) then
            n = n + 1_I4P
            cuts(n) = k
         endif
      endselect
   enddo
   n = n + 1_I4P
   cuts(n) = len(text, kind=I4P) + 1_I4P
   w = 1_I4P
   start = 1_I4P
   do k = 1_I4P, n
      w = max(w, cuts(k) - start)
      start = cuts(k) + 1_I4P
   enddo
   allocate(character(len=w) :: parts(n))
   start = 1_I4P
   do k = 1_I4P, n
      parts(k) = text(start:cuts(k) - 1_I4P)
      start = cuts(k) + 1_I4P
   enddo
   endfunction split_top


   pure function voxel_word(tokens) result(yes)
   !< Whether a `set`/`unset` names a voxel option: `vgrid`, `vxrange`, `vyrange`, `vzrange`, `isosurface`.
   type(token_object), intent(in) :: tokens(:) !< Statement tokens.
   logical                        :: yes       !< A voxel option.

   yes = .false.
   if (size(tokens) < 2) return
   yes = keyword(tokens(2)%text, 'vgrid', 5_I4P) .or. keyword(tokens(2)%text, 'vxrange', 3_I4P) .or. &
         keyword(tokens(2)%text, 'vyrange', 3_I4P) .or. keyword(tokens(2)%text, 'vzrange', 3_I4P)
   if (keyword(tokens(1)%text, 'set', 2_I4P)) yes = yes .or. keyword(tokens(2)%text, 'isosurface', 7_I4P)
   endfunction voxel_word
   function font_spec(self, tokens, i, font, iostat, iomsg, terminal) result(ok)
   !< The font after the `font` word at token `i` (gnuplot `font "family:Bold:Italic,size"`, a string expression),
   !< `i` left on its last token; a text element's size in px (`element_scale`), the `terminal`'s as given.
   class(script_state),          intent(inout) :: self      !< Interpreter.
   type(token_object),            intent(in)    :: tokens(:) !< Tokens.
   integer(I4P),                  intent(inout) :: i         !< The `font` word in, the spec's last token out.
   type(font_object),             intent(out)   :: font      !< Font.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   logical,             intent(in), optional    :: terminal  !< The terminal's font.
   logical                                      :: ok        !< Success.
   character(len=:), allocatable                :: text      !< Spec.

   font = font_object()
   iostat = 0_I4P
   iomsg = ''
   ok = i < size(tokens, kind=I4P)
   if (.not. ok) then
      call fail('font needs a "name,size"', iostat, iomsg)
      return
   endif
   i = i + 1_I4P
   ok = string_expression(self, tokens, i, text, iostat, iomsg)
   if (.not. ok) then
      iomsg = 'font: '//iomsg
      return
   endif
   font = font_of(text)
   if (.not. present(terminal)) font%size = font%size * self%element_scale
   ! a family foresight has no font for: measured with the sans face, as the docs say (once per family and run)
   if (len_trim(font%family) > 0) then
      block
         integer(I4P) :: family !< Compiled-in family.
         logical      :: known  !< The family is compiled in.

         call family_face(font%family, family, known)
         if (.not. known .and. index(self%warned_families, '|'//trim(font%family)//'|') == 0) then
            if (len_trim(self%warned_families) + len_trim(font%family) + 2 <= len(self%warned_families)) &
               self%warned_families = trim(self%warned_families)//'|'//trim(font%family)//'|'
            write(error_unit, '(A)') 'foresight: warning: font family "'//trim(font%family)// &
                                     '" not compiled in: texts measured with the sans face (Liberation Sans)'
         endif
      endblock
   endif
   endfunction font_spec


   function hit_text(self, w, j) result(text)
   !< The string expression "x : y" of hit `j` of the watchpoint `w`, each coordinate in its axis's tick format
   !< (gnuplot's apply_tic_format: %.3h for the default "% h", a time axis by its format).
   class(script_state), intent(in) :: self !< Interpreter.
   type(watch_object),   intent(in) :: w    !< Watchpoint.
   integer(I4P),         intent(in) :: j    !< Hit.
   character(len=:), allocatable    :: text !< Text.

   text = coordinate(1_I4P)//'." : ".'//coordinate(2_I4P)
   contains
      function coordinate(c) result(expression)
      !< The string expression of coordinate `c` (1 x, 2 y).
      integer(I4P), intent(in)      :: c          !< Coordinate.
      character(len=:), allocatable :: expression !< Expression.
      character(len=:), allocatable :: fmt        !< Tick format.
      logical                       :: time       !< A time axis.

      fmt = ''
      time = .false.
      associate(panel => self%figure%panels(w%panel))
         if (c == 1_I4P) then
            if (allocated(panel%xaxis%tics%format)) fmt = panel%xaxis%tics%format
            time = panel%xaxis%time
         else
            if (allocated(panel%yaxis%tics%format)) fmt = panel%yaxis%tics%format
            time = panel%yaxis%time
         endif
      endassociate
      if (len(fmt) == 0 .or. fmt == '% h' .or. fmt == '% g') fmt = '%.3h'
      if (time) then
         expression = "strftime('"//fmt//"', "//real_text(w%hits(c, j))//')'
      else
         expression = "gprintf('"//fmt//"', "//real_text(w%hits(c, j))//')'
      endif
      endfunction coordinate
   endfunction hit_text

endmodule foresight_script_util
