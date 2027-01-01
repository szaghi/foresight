!< foresight_script, gnuplot subset script interpreter.
module foresight_script
!< foresight_script, gnuplot subset script interpreter.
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
use foresight_script_binary, only : inline_binary
use foresight_script_annotations, only : voxel_option, voxel_statement
use foresight_script_commands
use foresight_script_set_axes, only : set_axes_command
use foresight_script_set_style, only : set_style_command, script_unset_command
use foresight_script_plot, only : script_plot_command

implicit none
private
public :: script_object

type, extends(script_state) :: script_object
   !< Script interpreter (extends `script_state` with no added data components).
   contains
      procedure, pass(self) :: execute
      procedure, pass(self) :: init
      procedure, pass(self) :: run_file
      procedure, pass(self) :: run_text
      procedure, pass(self) :: assignment
      procedure, pass(self) :: plot_command
      procedure, pass(self) :: set_command
      procedure, pass(self) :: unset_command
      procedure, pass(self), private :: do_block
      procedure, pass(self), private :: set_for
      procedure, pass(self), private :: while_block
      procedure, pass(self), private :: if_block
      procedure, pass(self), private :: run_body
      procedure, pass(self), private :: old_if_line
      procedure, pass(self), private :: run_list
      procedure, pass(self), private :: run_loops
      procedure, pass(host) :: host_block => run_block
      procedure, pass(host) :: host_store => store_variable
      procedure, pass(host) :: host_fetch => fetch_variable
      procedure, pass(host) :: host_element_store => store_element
      procedure, pass(host) :: host_element_fetch => fetch_element
      procedure, pass(host) :: host_voxel => fetch_voxel
      procedure, pass(host) :: host_palette => palette_value
endtype script_object

contains

   recursive subroutine set_command(self, tokens, iostat, iomsg)
   !< `set` options dispatcher.
   class(script_object),          intent(inout) :: self      !< Interpreter.
   type(token_object),            intent(in)    :: tokens(:) !< Option tokens.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   character(len=:), allocatable                :: option    !< Option word.
   logical                                      :: r_named   !< Option names r axis alone.
   logical                                      :: handled   !< Handled by set_axes_command.

   iostat = 0_I4P
   iomsg = ''
   if (size(tokens) == 0) then
      call fail('set: missing option', iostat, iomsg)
      return
   endif
   r_named = .false.
   if (size(tokens) >= 2) r_named = tokens(2)%text == 'r'
   option = tokens(1)%text
   if (len(option) > 2) then
      if (option(1:2) == 'no' .and. option(3:3) /= 'n') then
         block
            type(token_object), allocatable :: words(:) !< The option without its `no`.

            words = tokens
            words(1)%text = option(3:)
            call self%unset_command(words, iostat, iomsg)
         endblock
         return
      endif
   endif
   call set_axes_command(self, tokens, option, r_named, handled, iostat, iomsg)
   if (.not. handled) call set_style_command(self, tokens, option, iostat, iomsg)
   endsubroutine set_command

   recursive subroutine unset_command(self, tokens, iostat, iomsg)
   !< `unset` options dispatcher.
   class(script_object),          intent(inout) :: self      !< Interpreter.
   type(token_object),            intent(in)    :: tokens(:) !< Option tokens.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.

   call script_unset_command(self, tokens, iostat, iomsg)
   endsubroutine unset_command

   recursive subroutine plot_command(self, tokens, text, iostat, iomsg, three_d)
   !< `plot` / `splot` dispatcher.
   class(script_object),          intent(inout) :: self      !< Interpreter.
   type(token_object),            intent(in)    :: tokens(:) !< Items tokens.
   character(len=*),              intent(in)    :: text      !< Source text.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   logical,             optional, intent(in)    :: three_d   !< A splot.

   call script_plot_command(self, tokens, text, iostat, iomsg, three_d)
   endsubroutine plot_command

   subroutine init(self, output, theme)
   !< Reset the interpreter; plots go to `output` until `set output`, in the output `theme` (see foresight_theme, blank
   !< or absent: `classic`) until `set terminal ... theme`.
   class(script_object), intent(inout)        :: self   !< Interpreter.
   character(len=*),     intent(in)           :: output !< Default output file.
   character(len=*),     intent(in), optional :: theme  !< Default output theme.

   call self%figure%init
   ! gnuplot's enhanced text, on by default in the scripts (its svg and dumb terminals)
   call self%figure%set_enhanced(.true.)
   ! gnuplot's default tick labels, `% h` (100000, not 1x10^5): the scripts' (the library keeps its rule)
   self%figure%gnuplot_labels = .true.
   if (present(theme)) then
      if (len_trim(theme) > 0) call self%figure%set_theme(name=trim(theme))
   endif
   self%output = output
   self%default_output = output
   self%output_set = .false.
   self%multiplot = .false.
   self%layout_kept = .false.
   self%advance_pending = .false.
   self%previous_file = ''
   self%last_plot = ''
   if (allocated(self%data_files)) deallocate(self%data_files)
   allocate(self%data_files(0))
   if (allocated(self%mesh_runs)) deallocate(self%mesh_runs)
   allocate(self%mesh_runs(0))
   if (allocated(self%mesh_steps)) deallocate(self%mesh_steps)
   allocate(self%mesh_steps(0))
   self%data_style = 'lines'
   self%function_style = 'lines'
   self%data_curve = ''
   self%function_curve = ''
   self%autotitle = 'file'
   if (allocated(self%line_styles)) deallocate(self%line_styles)
   allocate(self%line_styles(0))
   self%separator = ''
   self%missing = ''
   self%comments = '#'
   self%column_headers = .false.
   self%datafile_markdown = .false.
   self%samples = 100_I4P
   self%isosamples = 10_I4P
   self%isosamples1 = 10_I4P
   self%samples2 = 100_I4P
   self%uv_range = reshape([-5.0_R8P, 5.0_R8P, -5.0_R8P, 5.0_R8P], [2, 2])
   self%rgbmax = 255.0_R8P
   self%chi_fraction = 0.6_R8P
   self%polar_grid = polar_grid_type()
   ! a new session: gnuplot's program settings at start, rand's seeds, no font warned about
   self%overflow_mode = OVERFLOW_FLOAT
   self%rand_seeds = 1234567890_I8P
   self%warned_families = ''
   self%palette_cb = [0.0_R8P, 1.0_R8P]
   self%palette_log = .false.
   self%minus_sign = .false.
   self%micro = .false.
   call self%symbols%clear
   call self%symbols%set_value('ARGC', 0.0_R8P, is_int=.true.)
   call self%symbols%set_array('ARGV', [character(len=1) ::])
   self%timefmt = '%d/%m/%y,%H:%M'
   self%symbols%timefmt = self%timefmt
   self%time_data = .false.
   self%fit_options = fit_settings()
   self%fit_verbosity = 'quiet'
   self%fit_logfile = ''
   self%fit_errorvariables = .true.
   self%fit_covariancevariables = .false.
   self%print_file = ''
   self%loop_depth = 0_I4P
   self%loop_signal = 0_I4P
   self%table = .false.
   self%table_file = ''
   self%table_sep = achar(9)
   self%table_markdown = .false.
   self%block_depth = 0_I4P
   self%returned = .false.
   if (allocated(self%locals)) deallocate(self%locals)
   allocate(self%locals(0))
   self%exit_status = 0_I4P
   self%drew = .false.
   self%dummy = ''
   self%dummies = ''
   self%mapping = 0_I4P
   self%parametric = .false.
   self%encoding = 'default'
   self%term_name = 'html'
   if (len(output) > 4) then
      if (output(len(output) - 3:) == '.svg') self%term_name = 'svg'
      if (output(len(output) - 3:) == '.png') self%term_name = 'png'
   endif
   call gnuplot_values(self)
   call default_styles(self)
   endsubroutine init


   recursive subroutine run_block(host, name, args, result, ok, message)
   !< gnuplot 6.0 function block `name` called on `args` (expression_host's `host_block`): its body run by the
   !< interpreter with ARGC and ARGV the arguments (restored after), the variables made `local` restored when it ends;
   !< the value of its `return`, `ok` false if none (undefined) or if it failed (`message`).
   class(script_object),          intent(inout) :: host      !< Interpreter.
   character(len=*),              intent(in)  :: name       !< Block name.
   type(value_object),            intent(in)  :: args(:)    !< Arguments.
   type(value_object),            intent(out) :: result     !< Returned value.
   logical,                       intent(out) :: ok         !< A value returned.
   character(len=:), allocatable, intent(out) :: message    !< Error, empty if none.
   type(saved_variable)                       :: saved_argc !< ARGC before.
   type(saved_array)                          :: saved_argv !< ARGV before.
   type(value_list)                           :: argv       !< The arguments, as ARGV.
   type(local_state), allocatable             :: kept(:)    !< Locals of the callers.
   character(len=:), allocatable              :: body       !< Block body.
   character(len=:), allocatable              :: msg        !< Error of the body.
   integer(I4P)                               :: first      !< Locals before the call.
   integer(I4P)                               :: k          !< Counter.
   integer(I4P)                               :: iostat     !< Status.
   logical                                    :: found      !< Block found.
   logical                                    :: returned   !< A value returned.

   ok = .false.
   message = ''
   if (host%block_depth >= 250_I4P) then
      message = 'recursion depth limit exceeded'
      return
   endif
   call host%symbols%string_of(name, body, found)
   if (.not. found .or. .not. host%symbols%is_block(name)) then
      message = 'Not a function block: '//name
      return
   endif
   call host%symbols%save_variable('ARGC', saved_argc)
   call host%symbols%save_array('ARGV', saved_argv)
   call host%symbols%set_value('ARGC', real(size(args), R8P), is_int=.true.)
   allocate(argv%items(size(args)), argv%set(size(args)))
   do k = 1_I4P, size(args, kind=I4P)
      argv%items(k) = args(k)
   enddo
   argv%set = .true.
   call host%symbols%store_array('ARGV', argv, iostat, msg)
   ! named parameters (`function $F(a, b) << EOD`): `local NAME = ARGV[k]` for each argument given, as gnuplot
   if (len(body) > 8) then
      if (body(1:8) == '#params ') then
         block
            character(len=:), allocatable :: names !< Parameter names.
            character(len=:), allocatable :: one   !< One name.
            integer(I4P)                  :: e     !< End of the first line.
            integer(I4P)                  :: c     !< Comma.
            integer(I4P)                  :: n     !< Parameter counter.

            e = index(body, new_line('a'), kind=I4P)
            if (e == 0_I4P) e = len(body, kind=I4P) + 1_I4P
            names = body(9:e - 1_I4P)
            n = 0_I4P
            do while (len_trim(names) > 0 .and. n < size(args, kind=I4P))
               c = index(names, ',', kind=I4P)
               if (c == 0_I4P) c = len(names, kind=I4P) + 1_I4P
               one = trim(adjustl(names(1:c - 1_I4P)))
               n = n + 1_I4P
               if (len(one) > 0) body = 'local '//one//' = ARGV['//int_str(int(n, I8P))//']'//new_line('a')//body
               if (c > len(names)) exit
               names = names(c + 1_I4P:)
            enddo
         endblock
      endif
   endif
   first = size(host%locals, kind=I4P)
   host%block_depth = host%block_depth + 1_I4P
   host%returned = .false.
   call host%run_text(body, iostat, msg, source=name)
   if (host%loop_signal == 3_I4P) host%loop_signal = 0_I4P
   returned = host%returned
   if (returned) result = host%return_value
   host%returned = .false.
   do k = size(host%locals, kind=I4P), first + 1_I4P, -1_I4P
      call host%symbols%restore_array(host%locals(k)%a)
      call host%symbols%restore(host%locals(k)%v)
   enddo
   if (size(host%locals, kind=I4P) > first) then
      ! through a temporary (nvfortran 26.9: see foresight_tokens push)
      allocate(kept(first))
      if (first > 0_I4P) kept(:) = host%locals(1:first)
      call move_alloc(kept, host%locals)
   endif
   call host%symbols%restore(saved_argc)
   call host%symbols%restore_array(saved_argv)
   host%block_depth = host%block_depth - 1_I4P
   if (iostat /= 0_I4P) then
      message = msg
      return
   endif
   ok = returned
   endsubroutine run_block


   recursive subroutine run_file(self, file, iostat, iomsg, args)
   !< Run the script `file`. With `args` (as gnuplot's `gnuplot -c FILE ARG1 ...`), ARG0 is the file name, ARG1 to
   !< ARG9 the arguments (empty beyond them), ARGC their number.
   class(script_object),          intent(inout)        :: self    !< Interpreter.
   character(len=*),              intent(in)           :: file    !< Script file.
   integer(I4P),                  intent(out)          :: iostat  !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg   !< Error message.
   character(len=*),              intent(in), optional :: args(:) !< Script arguments, at most 9.
   character(len=*), parameter                         :: DIGITS = '0123456789' !< Argument numbers.
   integer(I4P)                                        :: k       !< Argument counter.
   character(len=:), allocatable                :: text    !< Script text.
   character(len=256)                           :: message !< I/O message.
   integer(I4P)                                 :: unit    !< File unit.
   integer(I4P)                                 :: bytes   !< File size.

   iomsg = ''
   if (present(args)) then
      if (size(args) > 9) then
         call fail('at most 9 script arguments', iostat, iomsg)
         return
      endif
      call self%symbols%set_string('ARG0', file)
      do k = 1_I4P, 9_I4P
         if (k <= size(args, kind=I4P)) then
            call self%symbols%set_string('ARG'//DIGITS(k + 1_I4P:k + 1_I4P), trim(args(k)))
         else
            call self%symbols%set_string('ARG'//DIGITS(k + 1_I4P:k + 1_I4P), '')
         endif
      enddo
      call self%symbols%set_value('ARGC', real(size(args), R8P), is_int=.true.)
      call self%symbols%set_array('ARGV', args)
   endif
   open(newunit=unit, file=file, access='stream', form='unformatted', action='read', status='old', &
        iostat=iostat, iomsg=message)
   if (iostat /= 0_I4P) then
      iomsg = 'cannot open script "'//file//'": '//trim(message)
      return
   endif
   inquire(unit=unit, size=bytes)
   allocate(character(len=max(0_I4P, bytes)) :: text)
   if (bytes > 0_I4P) read(unit, iostat=iostat) text
   close(unit)
   if (iostat /= 0_I4P) then
      iomsg = 'cannot read script "'//file//'"'
      return
   endif
   call self%run_text(text, iostat, iomsg, source=file)
   ! a return ends this file only
   if (self%loop_signal == 3_I4P .and. self%block_depth == 0_I4P) self%loop_signal = 0_I4P
   endsubroutine run_file


   recursive subroutine run_text(self, text, iostat, iomsg, source)
   !< Run script `text`: lines ending in `\` continue on the next one; the first error stops the run. A line
   !< `$NAME << WORD` starts a datablock: the lines after it, as they are, up to a line starting with WORD; a line
   !< `function $NAME << WORD` a function block (gnuplot 6.0). A `return` ends the run.
   class(script_object),          intent(inout), target :: self      !< Interpreter.
   character(len=*),              intent(in)           :: text       !< Script text.
   integer(I4P),                  intent(out)          :: iostat     !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg      !< Error message, `source:line: ...`.
   character(len=*),              intent(in), optional :: source     !< Source name for messages.
   character(len=:), allocatable                       :: line       !< Logical line.
   character(len=:), allocatable                       :: name       !< Source name.
   integer(I4P)                                        :: start      !< Current physical line start.
   integer(I4P)                                        :: finish     !< Current physical line end.
   integer(I4P)                                        :: lineno     !< Current physical line number.
   integer(I4P)                                        :: first_line !< First physical line of the logical line.
   character(len=:), allocatable                       :: block      !< Lines of an open block, `{` not yet closed.
   character(len=:), allocatable                       :: code       !< Logical line without its comment.
   integer(I4P)                                        :: depth      !< Open braces of the block.
   integer(I4P)                                        :: block_line !< First line of the block.
   character(len=:), allocatable                       :: here_name  !< Datablock being read, empty if none.
   character(len=:), allocatable                       :: here_end   !< Its terminator.
   type(byte_buffer)                                   :: here_buf   !< Its lines.
   integer(I4P)                                        :: here_line  !< Its first line.
   logical                                             :: here_function !< A function block, not a datablock.
   character(len=:), allocatable                       :: here_params   !< Its parameter names, comma separated.
   integer(I4P)                                        :: semicolon     !< Last statement separator of the line.
   character(len=:), allocatable                       :: inline_quotes !< Quotes of the inline data items (`'-'`) of
                                                                        !< the pending line, empty if none.
   type(byte_buffer)                                   :: inline_buf    !< Lines of the inline data being read.
   character(len=:), allocatable                       :: pending       !< Line run once its inline data are read.
   character(len=:), allocatable                       :: data_line     !< An inline data line, blanks skipped.
   integer(I4P)                                        :: inline_k      !< Inline data item being read.
   integer(I4P)                                        :: pending_line  !< First line of the pending line.
   type(token_object), allocatable                     :: binary_files(:) !< Scratch files of binary inline data.

   ! after quit (or exit status N), nothing more runs
   if (self%loop_signal == 4_I4P) return
   here_function = .false.
   here_params = ''
   iostat = 0_I4P
   iomsg = ''
   inline_quotes = ''
   call inline_buf%clear
   pending = ''
   inline_k = 0_I4P
   pending_line = 0_I4P
   here_name = ''
   here_end = ''
   call here_buf%clear
   here_line = 0_I4P
   block = ''
   depth = 0_I4P
   block_line = 0_I4P
   name = 'script'
   if (present(source)) name = source
   line = ''
   lineno = 0_I4P
   first_line = 1_I4P
   start = 1_I4P
   do while (start <= len(text))
      finish = index(text(start:), new_line('a'), kind=I4P)
      if (finish == 0_I4P) then
         finish = len(text, kind=I4P)
      else
         finish = start + finish - 2_I4P
      endif
      lineno = lineno + 1_I4P
      if (len(inline_quotes) > 0) then
         ! inline data of the pending line (gnuplot's '-'): the lines up to one starting with `e`, blanks skipped
         line = text(start:finish)
         start = finish + 2_I4P
         if (len(line) > 0) then
            if (line(len(line):len(line)) == achar(13)) line = line(1:len(line) - 1)
         endif
         data_line = trim(adjustl(line))
         if (len(data_line) > 0) then
            if (data_line(1:1) == 'e') then
               call self%symbols%set_string(inline_name(inline_quotes(inline_k:inline_k), inline_k), &
                                            inline_buf%to_string())
               call inline_buf%clear
               inline_k = inline_k + 1_I4P
               line = ''
               if (inline_k > len(inline_quotes, kind=I4P)) then
                  inline_quotes = ''
                  first_line = pending_line
                  call take(pending)
                  if (iostat /= 0_I4P) return
                  if (self%loop_signal >= 3_I4P) exit
               endif
               cycle
            endif
         endif
         call inline_buf%put_line(line)
         line = ''
         cycle
      endif
      if (len(here_name) > 0) then
         ! a datablock line, as it is (a carriage return dropped)
         line = text(start:finish)
         start = finish + 2_I4P
         if (len(line) > 0) then
            if (line(len(line):len(line)) == achar(13)) line = line(1:len(line) - 1)
         endif
         if (index(line, here_end) == 1) then
            if (here_function) then
               if (len(here_params) > 0) then
                  call self%symbols%define_block(here_name, '#params '//here_params//new_line('a')//here_buf%to_string())
               else
                  call self%symbols%define_block(here_name, here_buf%to_string())
               endif
            else
               call self%symbols%set_string(here_name, here_buf%to_string())
            endif
            here_name = ''
            call here_buf%clear
         else
            call here_buf%put_line(line)
         endif
         line = ''
         cycle
      endif
      if (len(line) == 0) first_line = lineno
      line = line//text(start:finish)
      start = finish + 2_I4P
      if (len(line) > 0) then
         if (line(len(line):len(line)) == achar(13)) line = line(1:len(line) - 1)
      endif
      if (len(line) > 0) then
         if (line(len(line):len(line)) == '\') then
            line = line(1:len(line) - 1)
            cycle
         endif
      endif
      here_function = .false.
      if (len(block) == 0 .and. leading_word(line) == 'function') then
         ! function $NAME[(P1, ...)] << WORD: the parameter names kept as a first comment line of the body (`#params`),
         ! each bound to its argument when called (gnuplot 6.0's parnames)
         block
            character(len=:), allocatable :: head   !< The definition after `function`.
            integer(I4P)                  :: open   !< Opening parenthesis.
            integer(I4P)                  :: close  !< Closing parenthesis.
            integer(I4P)                  :: marker !< The `<<`.

            head = trim(adjustl(line(index(line, 'function') + 8:)))
            here_params = ''
            open = index(head, '(', kind=I4P)
            marker = index(head, '<<', kind=I4P)
            if (open > 0_I4P .and. marker > open) then
               close = index(head(1:marker - 1_I4P), ')', back=.true., kind=I4P)
               if (close > open) then
                  here_params = trim(adjustl(head(open + 1_I4P:close - 1_I4P)))
                  head = head(1:open - 1_I4P)//' '//head(marker:)
               endif
            endif
            here_function = heredoc(head, here_name, here_end)
         endblock
         if (.not. here_function) then
            call fail('function: function $NAME << WORD expected', iostat, iomsg)
            iomsg = name//':'//int_str(int(first_line, I8P))//': '//iomsg
            return
         endif
         call here_buf%clear
         here_line = first_line
         line = ''
         cycle
      endif
      if (len(block) == 0 .and. heredoc(line, here_name, here_end)) then
         call here_buf%clear
         here_line = first_line
         line = ''
         cycle
      endif
      if (len(block) == 0) then
         ! `set polar; $P << EOD`: the commands before the datablock run, then its lines are read, as gnuplot
         semicolon = last_semicolon(line)
         if (semicolon > 0_I4P) then
            if (heredoc(line(semicolon + 1_I4P:), here_name, here_end)) then
               call take(line(1:semicolon - 1_I4P))
               if (iostat /= 0_I4P) return
               call here_buf%clear
               here_line = first_line
               line = ''
               cycle
            endif
         endif
      endif
      if (len(block) == 0) then
         ! binary inline data (`'-' binary ...`): the bytes right after the statement, each item's into a scratch file
         if (index(line, "'-' binary") > 0 .or. index(line, '"-" binary') > 0) then
            call inline_binary(line, text, start, binary_files, iostat, iomsg)
            if (iostat /= 0_I4P) then
               iomsg = name//':'//int_str(int(first_line, I8P))//': '//iomsg
               return
            endif
            call take(line)
            block
               integer(I4P) :: f2, u2 !< File, unit.

               do f2 = 1_I4P, size(binary_files, kind=I4P)
                  open(newunit=u2, file=binary_files(f2)%text)
                  close(u2, status='delete')
               enddo
            endblock
            if (iostat /= 0_I4P) return
            line = ''
            if (self%loop_signal /= 0_I4P) exit
            cycle
         endif
         ! a plot of inline data ('-'): run once the data lines after it are read
         call inline_items(line, pending, inline_quotes)
         if (len(inline_quotes) > 0) then
            inline_k = 1_I4P
            call inline_buf%clear
            pending_line = first_line
            line = ''
            cycle
         endif
      endif
      call take(line)
      if (iostat /= 0_I4P) return
      line = ''
      ! a break or continue outside any block of a loaded or called script (gnuplot's): the script ends, its caller's
      ! loop acts on it
      if (self%loop_signal /= 0_I4P) exit
   enddo
   if (self%loop_signal == 1_I4P .or. self%loop_signal == 2_I4P) return
   if (self%loop_signal == 4_I4P) return
   if (self%loop_signal == 3_I4P) then
      ! return: the rest is not run; outside a function block, script text run directly ends here
      if (self%block_depth == 0_I4P .and. .not. present(source)) self%loop_signal = 0_I4P
      return
   endif
   ! a continuation on the last line
   if (len(line) > 0) call take(line)
   if (iostat /= 0_I4P) return
   if (len(block) > 0) then
      call fail('"{" not closed', iostat, iomsg)
      iomsg = name//':'//int_str(int(block_line, I8P))//': '//iomsg
   endif
   if (len(here_name) > 0) then
      call fail('datablock '//here_name//': no line "'//here_end//'" ends it', iostat, iomsg)
      iomsg = name//':'//int_str(int(here_line, I8P))//': '//iomsg
   endif
   if (len(inline_quotes) > 0) then
      call fail("inline data '-': no line ""e"" ends it", iostat, iomsg)
      iomsg = name//':'//int_str(int(pending_line, I8P))//': '//iomsg
   endif
   contains
      recursive subroutine take(logical_line)
      !< Execute a logical line, or keep it while a block (`do for [...] {`, `if (...) {`) is open.
      character(len=*), intent(in) :: logical_line !< Logical line.

      code = strip_comment(logical_line)
      if (len(block) == 0 .and. brace_balance(code) <= 0) then
         call process(logical_line, first_line)
         return
      endif
      if (len(block) == 0) block_line = first_line
      block = block//code//new_line('a')
      depth = depth + brace_balance(code)
      if (depth <= 0_I4P) then
         call process(block, block_line)
         block = ''
         depth = 0_I4P
      endif
      endsubroutine take

      recursive subroutine process(logical_line, at)
      !< Execute the statements of a logical line (or of a block over several lines) starting at line `at`.
      character(len=*), intent(in)    :: logical_line  !< Logical line.
      integer(I4P),     intent(in)    :: at            !< Its first line.
      type(token_object), allocatable :: statements(:) !< Statements.
      integer(I4P)                    :: s             !< Statement counter.
      integer(I4P)                    :: e             !< Last statement of an old if's line.

      call split_statements(logical_line, statements)
      ! gnuplot's GPVAL_LINENO: the last line read of the statement in its file (a continued line's last, the line
      ! closing a block for the statements in it)
      call self%symbols%set_value('GPVAL_LINENO', real(max(at, lineno), R8P), is_int=.true.)
      s = 1_I4P
      do while (s <= size(statements, kind=I4P))
         if (old_if(statements(s)%text)) then
            ! gnuplot's old one-line if: the statements of its line are its own
            e = same_line_end(logical_line, statements, s)
            call self%old_if_line(statements(s:e), iostat, iomsg)
            s = e
         else
            call self%execute(statements(s)%text, iostat, iomsg)
         endif
         if (iostat /= 0_I4P) then
            iomsg = name//':'//int_str(int(at, I8P))//': '//iomsg
            return
         endif
         if (self%loop_signal >= 3_I4P) return
         s = s + 1_I4P
      enddo
      endsubroutine process
   endsubroutine run_text


   recursive subroutine execute(self, statement, iostat, iomsg)
   !< Execute one statement.
   class(script_object),          intent(inout), target :: self !< Interpreter.
   character(len=*),              intent(in)    :: statement !< Statement.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   type(token_object), allocatable              :: tokens(:) !< Statement tokens.
   character(len=:), allocatable                :: command   !< Command word.
   character(len=:), allocatable                :: expanded  !< Statement after `@name` substitution.
   real(R8P)                                    :: cb_range(2) !< Color axis range of `palette(z)`.
   character(len=:), allocatable                :: text      !< String argument.
   integer(I4P)                                 :: i         !< Token counter.

   ! blocks, flow control (their bodies are expanded statement by statement, when they run)
   command = leading_word(statement)
   ! gnuplot's palette(z): the current panel's palette over its color axis as it stands (the last plot's, -10 to 10
   ! before any), a range set taking effect in a plot command, as gnuplot's axis setup before reading the data
   if (allocated(self%figure%panels)) then
      if (self%figure%current >= 1 .and. self%figure%current <= size(self%figure%panels)) then
      ! the range through a variable, not an array constructor: no argument temporary at each statement (ifx's debug
      ! check reports each one)
      associate(cb => self%figure%panels(self%figure%current)%cbaxis)
         if (cb%min_fixed .and. cb%max_fixed .and. (keyword(command, 'plot', 1_I4P) .or. &
                                                     keyword(command, 'splot', 2_I4P) .or. &
                                                     keyword(command, 'replot', 3_I4P))) then
            cb_range = [cb%min_user, cb%max_user]
         else
            cb_range = [cb%lo, cb%hi]
         endif
         self%palette_cb = cb_range
         self%palette_log = cb%log
      endassociate
      endif
   endif
   if (.not. is_word(command, 'do while if else')) then
      call expand_macros(self, statement, expanded, iostat, iomsg)
      if (iostat /= 0_I4P) return
      if (expanded /= statement) then
         call self%execute(expanded, iostat, iomsg)
         return
      endif
      call expand_backquotes(statement, expanded, iostat, iomsg)
      if (iostat /= 0_I4P) return
      if (expanded /= statement) then
         call self%execute(expanded, iostat, iomsg)
         return
      endif
   endif
   ! `eval(EXPR)`: the command and its parenthesized string, as `eval (EXPR)` (gnuplot's polygons.dem)
   if (command == 'eval') then
      block
         character(len=:), allocatable :: t !< Statement without leading blanks.

         t = trim(adjustl(statement))
         if (len(t) > 4) then
            if (t(5:5) == '(') then
               call self%execute('eval '//t(5:), iostat, iomsg)
               return
            endif
         endif
      endblock
   endif
   ! `set for [...] ...`, `unset for [...] ...` (not `set format`)
   if (keyword(command, 'set', 2_I4P) .or. keyword(command, 'unset', 3_I4P)) then
      if (for_follows(statement, command)) then
         call self%set_for(statement, iostat, iomsg)
         return
      endif
   endif
   select case (command)
   case ('do')
      call self%do_block(statement, iostat, iomsg)
      return
   case ('while')
      call self%while_block(statement, iostat, iomsg)
      return
   case ('if')
      call self%if_block(statement, iostat, iomsg)
      return
   case ('else')
      call fail('else without if (else follows "}" on the same line)', iostat, iomsg)
      return
   case ('exit', 'quit')
      ! gnuplot: exit [message "text"] ends the script file being read (a load returns to its caller); quit, exit
      ! gnuplot and exit status N end the whole run (N its status); exit error "text" fails with the text
      iostat = 0_I4P
      iomsg = ''
      call exit_command(self, statement, command, iostat, iomsg)
      return
   case ('return')
      ! gnuplot 6.0: the value of the running function block; outside one, the end of the script file being read
      iostat = 0_I4P
      iomsg = ''
      text = trim(adjustl(statement))
      text = trim(adjustl(text(7:)))
      self%returned = .false.
      if (len(text) > 0) then
         block
            type(value_object) :: v !< Returned value.

            call self%symbols%evaluate_constant(text, v, iostat, iomsg, &
                                                degrees=self%figure%panels(self%figure%current)%degrees, undefined=.true., &
                                                      host=self)
            if (iostat /= 0_I4P) then
               iomsg = 'return: '//iomsg
               return
            endif
            self%return_value = v
            self%returned = .true.
         endblock
      endif
      self%loop_signal = 3_I4P
      return
   case ('local')
      ! gnuplot 6.0: in a function block the variable (or array) is restored when the block ends; outside one, a plain
      ! assignment
      text = trim(adjustl(statement))
      text = trim(adjustl(text(6:)))
      if (self%block_depth > 0_I4P) then
         block
            character(len=:), allocatable :: local_name !< Variable name.
            type(local_state)             :: state      !< Its state before.
            integer(I4P)                  :: e          !< End of the name.

            local_name = text
            if (leading_word(local_name) == 'array') local_name = trim(adjustl(local_name(6:)))
            e = verify(local_name, UNAME_CHARS, kind=I4P)
            if (e > 0_I4P) local_name = local_name(1:e - 1_I4P)
            if (len(local_name) == 0) then
               call fail('local: a variable name is expected', iostat, iomsg)
               return
            endif
            call self%symbols%save_variable(local_name, state%v)
            call self%symbols%save_array(local_name, state%a)
            call push_local(self%locals, state)
         endblock
      endif
      call self%execute(text, iostat, iomsg)
      return
   case ('break', 'continue')
      iostat = 0_I4P
      iomsg = ''
      if (trim(adjustl(statement)) /= command) then
         call fail(command//' takes nothing after it', iostat, iomsg)
      elseif (self%loop_depth == 0_I4P) then
         call fail(command//' outside a loop', iostat, iomsg)
      else
         self%loop_signal = merge(1_I4P, 2_I4P, command == 'break')
      endif
      return
   case ('scene')
      call dispatch_scene_block(statement, iostat, iomsg)
      return
   case ('scene_grid')
      call dispatch_scene_grid_block(statement, iostat, iomsg)
      return
   case ('temporal')
      call dispatch_temporal_cmd(statement, iostat, iomsg)
      return
   endselect
   ! gnuplot 6.0's `voxel(x,y,z) = value`, not a function definition
   block
      character(len=:), allocatable :: lead !< The statement, its leading blanks removed.

      lead = adjustl(statement)
      if (len(lead) > 6) then
         if (lead(1:6) == 'voxel(' .or. lead(1:7) == 'voxel (') then
            allocate(tokens(0))
            call voxel_statement(self, 'voxel', tokens, statement, iostat, iomsg)
            return
         endif
      endif
   endblock
   if (self%assignment(statement, iostat, iomsg)) return
   call tokenize(statement, tokens, iostat, iomsg)
   if (iostat /= 0_I4P) return
   if (size(tokens) == 0) return
   ! `rgb NAME`, a string variable holding the color (gnuplot reads a string expression there)
   do i = 2_I4P, size(tokens, kind=I4P)
      if (tokens(i)%kind /= TOKEN_WORD .or. tokens(i - 1_I4P)%kind /= TOKEN_WORD) cycle
      if (.not. keyword(tokens(i - 1_I4P)%text, 'rgbcolor', 3_I4P)) cycle
      if (is_word(tokens(i)%text, 'variable var')) cycle
      block
         character(len=:), allocatable :: value !< The variable's string.
         logical                       :: found !< A string variable.

         call self%symbols%string_of(tokens(i)%text, value, found)
         if (found) then
            tokens(i)%kind = TOKEN_STRING
            tokens(i)%text = value
         endif
      endblock
   enddo
   call resolve_colors(tokens, iostat, iomsg)
   if (iostat /= 0_I4P) return
   if (tokens(1)%kind /= TOKEN_WORD) then
      call fail('a command was expected, found "'//tokens(1)%text//'"', iostat, iomsg)
      return
   endif
   command = tokens(1)%text
   ! in a multiplot, the first command after a plot opens the next panel (the multiplot options excepted)
   if (self%advance_pending .and. (keyword(command, 'set', 2_I4P) .or. keyword(command, 'unset', 3_I4P) .or. &
                                   keyword(command, 'plot', 1_I4P) .or. keyword(command, 'splot', 2_I4P) .or. &
                                   keyword(command, 'reset', 3_I4P) .or. keyword(command, 'clear', 2_I4P))) then
      if (.not. is_multiplot_option(tokens)) then
         if (self%figure%layout .and. self%figure%current >= size(self%figure%panels, kind=I4P)) then
            call fail('multiplot: the layout is full', iostat, iomsg)
            return
         endif
         call self%figure%next_panel
         self%advance_pending = .false.
      endif
   endif
   if (keyword(command, 'set', 2_I4P) .and. voxel_word(tokens)) then
      call voxel_option(self, tokens(2:), iostat, iomsg)
   elseif (keyword(command, 'set', 2_I4P)) then
      call self%set_command(tokens(2:), iostat, iomsg)
   elseif (keyword(command, 'unset', 3_I4P) .and. voxel_word(tokens)) then
      call voxel_statement(self, 'unset', tokens, statement, iostat, iomsg)
   elseif (keyword(command, 'unset', 3_I4P)) then
      call self%unset_command(tokens(2:), iostat, iomsg)
   elseif (command == 'vclear' .or. command == 'vfill' .or. command == 'vgfill') then
      call voxel_statement(self, command, tokens, statement, iostat, iomsg)
   elseif (keyword(command, 'plot', 1_I4P)) then
      self%last_plot = after_command(statement)
      self%last_splot = .false.
      call self%plot_command(tokens(2:), statement, iostat, iomsg)
   elseif (keyword(command, 'splot', 2_I4P)) then
      self%last_plot = after_command(statement)
      self%last_splot = .true.
      call self%plot_command(tokens(2:), statement, iostat, iomsg, three_d=.true.)
   elseif (command == 'fit') then
      call fit_command(self, tokens(2:), statement, iostat, iomsg)
   elseif (keyword(command, 'print', 2_I4P)) then
      call print_command(self, after_command(statement), iostat, iomsg)
   elseif (keyword(command, 'stats', 4_I4P)) then
      call stats_command(self, tokens(2:), iostat, iomsg)
   elseif (keyword(command, 'load', 1_I4P) .or. keyword(command, 'call', 3_I4P)) then
      call call_command(self, tokens, keyword(command, 'call', 3_I4P), iostat, iomsg)
   elseif (keyword(command, 'system', 2_I4P)) then
      ! the command runs with the standard output shared
      i = 2_I4P
      if (size(tokens) < 2) then
         call fail('system: a command string is expected', iostat, iomsg)
         return
      endif
      if (.not. string_expression(self, tokens, i, text, iostat, iomsg)) then
         iomsg = 'system: '//iomsg
         return
      endif
      if (i < size(tokens, kind=I4P)) then
         call fail('system: unexpected "'//tokens(i + 1_I4P)%text//'"', iostat, iomsg)
         return
      endif
      flush(output_unit)
      call execute_command_line(text, wait=.true.)
   elseif (keyword(command, 'reset', 3_I4P)) then
      call reset_command(self, tokens(2:), iostat, iomsg)
   elseif (keyword(command, 'pause', 2_I4P)) then
      call pause_command(self, tokens(2:), iostat, iomsg)
   elseif (command == 'bind') then
      ! gnuplot's hot keys of the interactive terminals: nothing to bind on a page
      continue
   elseif (command == 'reread') then
      call fail('reread is deprecated in gnuplot 6.0, not supported: loop with while (1) { plot ...; pause N }', &
                iostat, iomsg)
   elseif (command == 'array') then
      call array_command(self%symbols, after_command(statement), self%figure%panels(self%figure%current)%degrees, &
                         iostat, iomsg, host=self)
   elseif (keyword(command, 'clear', 2_I4P)) then
      ! gnuplot's `clear`: in a multiplot, the area of the next plot (its origin and size) painted with the page color
      ! before it is drawn; otherwise nothing to do, a plot replacing the page
      if (size(tokens) > 1) then
         call fail('clear: unexpected "'//tokens(2)%text//'"', iostat, iomsg)
         return
      endif
      if (self%multiplot) self%figure%panels(self%figure%current)%cleared = .true.
   elseif (keyword(command, 'eval', 3_I4P)) then
      ! the string, run as script lines
      i = 2_I4P
      if (size(tokens) < 2) then
         call fail('eval: a string is expected', iostat, iomsg)
         return
      endif
      if (.not. string_expression(self, tokens, i, text, iostat, iomsg)) then
         iomsg = 'eval: '//iomsg
         return
      endif
      if (i < size(tokens, kind=I4P)) then
         call fail('eval: unexpected "'//tokens(i + 1_I4P)%text//'"', iostat, iomsg)
         return
      endif
      call self%run_text(text, iostat, iomsg, source='eval')
   elseif (keyword(command, 'undefine', 3_I4P)) then
      ! variables, arrays and datablocks; NAME* every variable whose name starts with NAME; as gnuplot nothing after
      ! undefine does nothing, a word not starting as a name is "Not a variable name", a name and more (a*b) is ignored
      do i = 2_I4P, size(tokens, kind=I4P)
         text = tokens(i)%text
         if (tokens(i)%kind /= TOKEN_WORD .or. len(text) == 0) then
            call fail('undefine: not a variable name: "'//text//'"', iostat, iomsg)
            return
         endif
         if (scan(text(1:1), UNAME_START//'$') == 0) then
            call fail('undefine: not a variable name: "'//text//'"', iostat, iomsg)
            return
         endif
         if (index(text(1:len(text) - 1), '*') > 0) cycle
         ! gnuplot's own variables stay (undefine GPVAL_* does nothing to them)
         if (index(text, 'GPVAL_') == 1) cycle
         if (text(len(text):len(text)) == '*') then
            call self%symbols%remove_prefix(text(1:len(text) - 1))
         else
            call self%symbols%remove(text)
         endif
      enddo
   elseif (keyword(command, 'replot', 3_I4P)) then
      if (len(self%last_plot) == 0) then
         call fail('replot: no previous plot', iostat, iomsg)
         return
      endif
      if (size(tokens) > 1) self%last_plot = self%last_plot//', '//after_command(statement)
      call tokenize(self%last_plot, tokens, iostat, iomsg)
      if (iostat /= 0_I4P) return
      call resolve_colors(tokens, iostat, iomsg)
      if (iostat /= 0_I4P) return
      call self%plot_command(tokens, self%last_plot, iostat, iomsg, three_d=self%last_splot)
   elseif (keyword(command, 'refresh', 3_I4P)) then
      ! gnuplot redraws the last plot from its stored data: the data are read again here, the same files
      if (len(self%last_plot) == 0) then
         call fail('refresh: no previous plot', iostat, iomsg)
         return
      endif
      if (.not. no_more(tokens, 2_I4P, iostat, iomsg)) return
      call tokenize(self%last_plot, tokens, iostat, iomsg)
      if (iostat /= 0_I4P) return
      call resolve_colors(tokens, iostat, iomsg)
      if (iostat /= 0_I4P) return
      call self%plot_command(tokens, self%last_plot, iostat, iomsg, three_d=self%last_splot)
   elseif (command == 'test') then
      ! gnuplot's test pages: `test palette`, the palette's profiles; `test` and `test terminal`, the terminal's
      if (size(tokens) > 1) then
         if (keyword(tokens(2)%text, 'palette', 3_I4P)) then
            call test_palette(self, iostat, iomsg)
            return
         endif
      endif
      call test_terminal(self, tokens, iostat, iomsg)
   elseif (keyword(command, 'show', 2_I4P)) then
      ! gnuplot `show ...` prints settings: nothing here, as a script runs on, but the watchpoints' hits (gnuplot's
      ! show_watchpoints, on the standard error)
      if (size(tokens) > 1) then
         if (keyword(tokens(2)%text, 'watchpoints', 5_I4P)) call show_watchpoints(self, iostat, iomsg)
      endif
   else
      call fail('unsupported command "'//command//'"', iostat, iomsg)
   endif
   endsubroutine execute


   recursive function assignment(self, statement, iostat, iomsg) result(done)
   !< gnuplot's `NAME = expression` (a user variable, its value now) or `NAME(P1, ...) = expression` (a user function):
   !< an `=` right after the name or the parameter list, not `==`. False if `statement` is neither.
   class(script_object),          intent(inout) :: self      !< Interpreter.
   character(len=*),              intent(in)    :: statement !< Statement.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   logical                                      :: done      !< An assignment or a definition.
   character(len=*), parameter   :: LETTERS = UNAME_START
   character(len=:), allocatable :: s       !< Statement, leading blanks removed.
   character(len=:), allocatable :: name    !< Symbol name.
   character(len=:), allocatable :: list    !< Parameter list.
   character(len=:), allocatable :: rhs     !< Right-hand side (a copy: nvfortran 26.9 blanks an associate name
                                            !< of a substring).
   character(len=64), allocatable :: params(:) !< Parameters.
   integer(I4P)                  :: k       !< Character counter.
   integer(I4P)                  :: e       !< Name end.
   integer(I4P)                  :: close   !< Closing parenthesis.
   integer(I4P)                  :: comma   !< Parameter separator.
   logical                       :: is_function !< A function definition.
   type(value_list)              :: elements    !< An array's elements.
   logical                       :: listed      !< An array or a slice.

   iostat = 0_I4P
   iomsg = ''
   done = .false.
   s = trim(adjustl(statement))
   if (len(s) == 0) return
   if (scan(s(1:1), LETTERS) == 0) return
   e = verify(s, UNAME_CHARS, kind=I4P)
   if (e == 0_I4P) return
   name = s(1:e - 1_I4P)
   k = e
   is_function = .false.
   if (s(k:k) == '[' .and. self%symbols%is_array(name)) then
      ! an array element, `A[i] = expression`
      close = closing_bracket(s, k)
      if (close == 0_I4P) return
      list = s(k + 1_I4P:close - 1_I4P)
      k = close + 1_I4P
      do while (k <= len(s, kind=I4P))
         if (s(k:k) /= ' ' .and. s(k:k) /= achar(9)) exit
         k = k + 1_I4P
      enddo
      if (k > len(s, kind=I4P)) return
      if (s(k:k) /= '=') return
      if (k < len(s, kind=I4P)) then
         if (s(k + 1_I4P:k + 1_I4P) == '=') return
      endif
      done = .true.
      rhs = s(k + 1_I4P:)
      call self%symbols%assign_element(name, list, trim(adjustl(rhs)), iostat, iomsg, &
                                       degrees=self%figure%panels(self%figure%current)%degrees, host=self)
      return
   endif
   if (s(k:k) == '(') then
      close = index(s(k:), ')', kind=I4P)
      if (close == 0_I4P) return
      list = s(k + 1_I4P:k + close - 2_I4P)
      k = k + close
      is_function = .true.
   endif
   do while (k <= len(s, kind=I4P))
      if (s(k:k) /= ' ' .and. s(k:k) /= achar(9)) exit
      k = k + 1_I4P
   enddo
   if (k > len(s, kind=I4P)) return
   if (s(k:k) /= '=') return
   if (k < len(s, kind=I4P)) then
      if (s(k + 1_I4P:k + 1_I4P) == '=') return
   endif
   done = .true.
   rhs = s(k + 1_I4P:)
   if (is_function) then
      allocate(params(0))
      do while (len_trim(list) > 0)
         comma = index(list, ',', kind=I4P)
         if (comma == 0_I4P) comma = len(list, kind=I4P) + 1_I4P
         params = [character(len=64) :: params, adjustl(list(1:comma - 1_I4P))]
         list = list(min(comma + 1_I4P, len(list, kind=I4P) + 1_I4P):)
      enddo
      call self%symbols%define(name, params, trim(adjustl(rhs)), iostat, iomsg)
      ! gnuplot's GPFUN_NAME: the definition as written
      if (iostat == 0_I4P) call self%symbols%set_string('GPFUN_'//trim(name), trim(adjustl(s)))
   else
      ! an array or a slice of one makes an array, gnuplot's B = A[2:3]
      call self%symbols%array_value(rhs, elements, listed, iostat, iomsg, &
                                    degrees=self%figure%panels(self%figure%current)%degrees, host=self)
      if (iostat /= 0_I4P) return
      if (listed) then
         call self%symbols%store_array(name, elements, iostat, iomsg)
         return
      endif
      call self%symbols%assign(name, trim(adjustl(rhs)), iostat, iomsg, &
                               degrees=self%figure%panels(self%figure%current)%degrees, host=self)
   endif
   endfunction assignment


   recursive subroutine do_block(self, statement, iostat, iomsg)
   !< gnuplot `do for [i = a:b[:c]] [for [...]] { ... }` and `do for [w in "words"] { ... }`: the body run for each value,
   !< the clauses nested left to right; the loop variable is local to the loop (its value before is restored, or it is
   !< removed), bounds are truncated to integers, `break` leaves the whole `do`, `continue` its innermost clause.
   class(script_object),          intent(inout) :: self      !< Interpreter.
   character(len=*),              intent(in)    :: statement !< The whole statement.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   type(token_object), allocatable              :: specs(:)  !< `for` clauses, brackets removed.
   character(len=:), allocatable                :: rest      !< Text still to read.
   character(len=:), allocatable                :: after     !< Text after a part read.
   character(len=:), allocatable                :: body      !< Block body.

   iostat = 0_I4P
   iomsg = ''
   rest = trim(adjustl(statement))
   rest = trim(adjustl(rest(3:)))
   call for_clauses(rest, specs, iostat, iomsg)
   if (iostat /= 0_I4P) then
      iomsg = 'do '//iomsg
      return
   endif
   if (size(specs) == 0) then
      call fail('do: for [...] expected', iostat, iomsg)
      return
   endif
   if (.not. block_body(rest, body, after)) then
      call fail('do for: { ... } expected after the clauses', iostat, iomsg)
      return
   endif
   rest = after
   if (len(rest) > 0) then
      call fail('do for: unexpected "'//rest//'" after the block', iostat, iomsg)
      return
   endif
   self%loop_depth = self%loop_depth + 1_I4P
   call self%run_loops(specs, 1_I4P, body, iostat, iomsg)
   self%loop_depth = self%loop_depth - 1_I4P
   if (self%loop_signal < 3_I4P) self%loop_signal = 0_I4P
   endsubroutine do_block


   recursive subroutine set_for(self, statement, iostat, iomsg)
   !< gnuplot `set for [i = a:b] OPTION ...` and `unset for [...] OPTION`: the command run for each value of the
   !< clauses (nested left to right), the loop variable local to it, as `do for`.
   class(script_object),          intent(inout) :: self      !< Interpreter.
   character(len=*),              intent(in)    :: statement !< The whole statement.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   type(token_object), allocatable              :: specs(:)  !< `for` clauses, brackets removed.
   character(len=:), allocatable                :: command   !< `set` or `unset`, as written.
   character(len=:), allocatable                :: rest      !< Text after the clauses.

   rest = trim(adjustl(statement))
   command = leading_word(rest)
   rest = trim(adjustl(rest(len(command) + 1:)))
   call for_clauses(rest, specs, iostat, iomsg)
   if (iostat /= 0_I4P) then
      iomsg = command//' '//iomsg
      return
   endif
   if (len(rest) == 0) then
      call fail(command//' for: an option is expected after the clauses', iostat, iomsg)
      return
   endif
   self%loop_depth = self%loop_depth + 1_I4P
   call self%run_loops(specs, 1_I4P, command//' '//rest, iostat, iomsg)
   self%loop_depth = self%loop_depth - 1_I4P
   if (self%loop_signal < 3_I4P) self%loop_signal = 0_I4P
   endsubroutine set_for


   recursive subroutine while_block(self, statement, iostat, iomsg)
   !< gnuplot `while (condition) { ... }`: the body run while the condition (a number, not 0) holds.
   class(script_object),          intent(inout) :: self      !< Interpreter.
   character(len=*),              intent(in)    :: statement !< The whole statement.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   character(len=:), allocatable                :: rest      !< Text still to read.
   character(len=:), allocatable                :: after     !< Text after a part read.
   character(len=:), allocatable                :: condition !< Condition.
   character(len=:), allocatable                :: body      !< Block body.
   logical                                      :: holds     !< Condition true.

   iostat = 0_I4P
   iomsg = ''
   rest = trim(adjustl(statement))
   rest = trim(adjustl(rest(6:)))
   if (.not. parenthesized(rest, condition, after)) then
      call fail('while: (condition) expected', iostat, iomsg)
      return
   endif
   rest = after
   if (.not. block_body(rest, body, after)) then
      call fail('while: { ... } expected after the condition', iostat, iomsg)
      return
   endif
   rest = after
   if (len(rest) > 0) then
      call fail('while: unexpected "'//rest//'" after the block', iostat, iomsg)
      return
   endif
   self%loop_depth = self%loop_depth + 1_I4P
   do
      call truth_of(self, condition, holds, iostat, iomsg)
      if (iostat /= 0_I4P) then
         iomsg = 'while: '//iomsg
         exit
      endif
      if (.not. holds) exit
      call self%run_body(body, iostat, iomsg)
      if (iostat /= 0_I4P .or. self%loop_signal == 1_I4P .or. self%loop_signal >= 3_I4P) exit
      self%loop_signal = 0_I4P
   enddo
   self%loop_depth = self%loop_depth - 1_I4P
   if (self%loop_signal < 3_I4P) self%loop_signal = 0_I4P
   endsubroutine while_block


   recursive subroutine if_block(self, statement, iostat, iomsg)
   !< gnuplot `if (condition) { ... } [else if (condition) { ... }]... [else { ... }]`: the first block whose condition
   !< holds is run. gnuplot's old one-line form, `if (condition) command`, is `old_if_line`'s.
   class(script_object),          intent(inout) :: self      !< Interpreter.
   character(len=*),              intent(in)    :: statement !< The whole statement.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   character(len=:), allocatable                :: rest      !< Text still to read.
   character(len=:), allocatable                :: after     !< Text after a part read.
   character(len=:), allocatable                :: condition !< Condition.
   character(len=:), allocatable                :: body      !< Block body.
   logical                                      :: holds     !< Condition true.
   logical                                      :: done      !< A block was run.

   iostat = 0_I4P
   iomsg = ''
   done = .false.
   rest = trim(adjustl(statement))
   rest = trim(adjustl(rest(3:)))
   do
      if (.not. parenthesized(rest, condition, after)) then
         call fail('if: (condition) expected', iostat, iomsg)
         return
      endif
      rest = after
      if (.not. block_body(rest, body, after)) then
         call fail('if: { ... } or a command expected after the condition', iostat, iomsg)
         return
      endif
      rest = after
      if (.not. done) then
         call truth_of(self, condition, holds, iostat, iomsg)
         if (iostat /= 0_I4P) then
            iomsg = 'if: '//iomsg
            return
         endif
         if (holds) then
            call self%run_body(body, iostat, iomsg)
            if (iostat /= 0_I4P) return
            done = .true.
         endif
      endif
      if (len(rest) == 0) return
      if (leading_word(rest) /= 'else') then
         call fail('if: unexpected "'//rest//'" after the block', iostat, iomsg)
         return
      endif
      rest = trim(adjustl(rest(5:)))
      if (leading_word(rest) == 'if') then
         rest = trim(adjustl(rest(3:)))
         cycle
      endif
      if (.not. block_body(rest, body, after)) then
         call fail('else: { ... } expected', iostat, iomsg)
         return
      endif
      rest = after
      if (len(rest) > 0) then
         call fail('else: unexpected "'//rest//'" after the block', iostat, iomsg)
         return
      endif
      if (.not. done) call self%run_body(body, iostat, iomsg)
      return
   enddo
   endsubroutine if_block


   recursive subroutine run_body(self, body, iostat, iomsg)
   !< Run the statements of a block body, stopping at a `break` or a `continue`.
   class(script_object),          intent(inout) :: self          !< Interpreter.
   character(len=*),              intent(in)    :: body          !< Body.
   integer(I4P),                  intent(out)   :: iostat        !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg         !< Error message.
   type(token_object), allocatable              :: statements(:) !< Statements.
   integer(I4P)                                 :: s             !< Statement counter.

   iostat = 0_I4P
   iomsg = ''
   call split_statements(body, statements)
   do s = 1_I4P, size(statements, kind=I4P)
      if (old_if(statements(s)%text)) then
         ! as gnuplot 6.0: the old one-line form only outside blocks
         call fail('Old-style if/else statement encountered inside brackets', iostat, iomsg)
         return
      endif
      call self%execute(statements(s)%text, iostat, iomsg)
      if (iostat /= 0_I4P .or. self%loop_signal /= 0_I4P) return
   enddo
   endsubroutine run_body


   recursive subroutine old_if_line(self, statements, iostat, iomsg)
   !< gnuplot's old one-line `if (condition) command; ...; [else command; ...]`: `statements` the if and the rest of its
   !< line; when the condition holds the commands up to an `else` run, else those after it (`else if` chains), as
   !< gnuplot 6.0 still runs it.
   class(script_object),          intent(inout) :: self          !< Interpreter.
   type(token_object),            intent(in)    :: statements(:) !< The if and the statements after it on its line.
   integer(I4P),                  intent(out)   :: iostat        !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg         !< Error message.
   type(token_object), allocatable              :: list(:)       !< The commands after the condition.
   character(len=:), allocatable                :: rest          !< Text after `if`.
   character(len=:), allocatable                :: condition     !< Condition.
   character(len=:), allocatable                :: after         !< First command.
   logical                                      :: holds         !< Condition true.
   integer(I4P)                                 :: e             !< The `else` statement, 0 if none.
   integer(I4P)                                 :: k             !< Counter.

   iostat = 0_I4P
   iomsg = ''
   rest = trim(adjustl(statements(1)%text))
   rest = trim(adjustl(rest(3:)))
   if (.not. parenthesized(rest, condition, after)) then
      call fail('if: (condition) expected', iostat, iomsg)
      return
   endif
   list = statements
   list(1)%text = trim(adjustl(after))
   e = 0_I4P
   do k = 2_I4P, size(list, kind=I4P)
      if (leading_word(list(k)%text) == 'else') then
         e = k
         exit
      endif
   enddo
   call truth_of(self, condition, holds, iostat, iomsg)
   if (iostat /= 0_I4P) then
      iomsg = 'if: '//iomsg
      return
   endif
   if (holds) then
      if (e == 0_I4P) e = size(list, kind=I4P) + 1_I4P
      call self%run_list(list(1:e - 1_I4P), iostat, iomsg)
   elseif (e > 0_I4P) then
      list(e)%text = trim(adjustl(list(e)%text(5:)))
      call self%run_list(list(e:), iostat, iomsg)
   endif
   endsubroutine old_if_line


   recursive subroutine run_list(self, statements, iostat, iomsg)
   !< Run `statements` in order (an old one-line if among them takes the rest), stopping at an error or a signal.
   class(script_object),          intent(inout) :: self          !< Interpreter.
   type(token_object),            intent(in)    :: statements(:) !< Statements.
   integer(I4P),                  intent(out)   :: iostat        !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg         !< Error message.
   integer(I4P)                                 :: s             !< Statement counter.

   iostat = 0_I4P
   iomsg = ''
   do s = 1_I4P, size(statements, kind=I4P)
      if (len_trim(statements(s)%text) == 0) cycle
      if (old_if(statements(s)%text)) then
         call self%old_if_line(statements(s:), iostat, iomsg)
         return
      endif
      call self%execute(statements(s)%text, iostat, iomsg)
      if (iostat /= 0_I4P .or. self%loop_signal /= 0_I4P) return
   enddo
   endsubroutine run_list


   recursive subroutine run_loops(self, specs, level, body, iostat, iomsg)
   !< Run clause `level` of `specs`, the inner clauses (or the body) for each of its values.
   class(script_object),          intent(inout) :: self      !< Interpreter.
   type(token_object),            intent(in)    :: specs(:)  !< `for` clauses.
   integer(I4P),                  intent(in)    :: level     !< Clause.
   character(len=*),              intent(in)    :: body      !< Block body.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   type(saved_variable)                         :: saved     !< The loop variable before the loop.
   character(len=:), allocatable                :: name      !< Loop variable.
   type(token_object), allocatable              :: list(:)   !< Words of the `in` list.
   integer(I8P)                                 :: k         !< Word counter.
   logical                                      :: is_words  !< `w in "..."`.

   call for_values(self, specs(level)%text, name, list, is_words, iostat, iomsg)
   if (iostat /= 0_I4P) then
      iomsg = 'do for ['//specs(level)%text//']: '//iomsg
      return
   endif
   call self%symbols%save_variable(name, saved)
   do k = 1_I8P, size(list, kind=I8P)
      call set_loop_variable(self, name, list(k)%text, is_words)
      call step
      if (iostat /= 0_I4P .or. self%loop_signal == 1_I4P .or. self%loop_signal >= 3_I4P) exit
   enddo
   call self%symbols%restore(saved)
   contains
      recursive subroutine step
      !< One value: the inner clauses, or the body; a `continue` ends this value only.
      if (level < size(specs, kind=I4P)) then
         call self%run_loops(specs, level + 1_I4P, body, iostat, iomsg)
      else
         call self%run_body(body, iostat, iomsg)
      endif
      if (self%loop_signal == 2_I4P) self%loop_signal = 0_I4P
      endsubroutine step

   endsubroutine run_loops


   subroutine store_variable(host, name, v)
   !< An assignment run by an expression (expression_host's `host_store`), `(a = 2, a + 1)`: the variable set.
   class(script_object), intent(inout) :: host !< Interpreter.
   character(len=*),   intent(in) :: name !< Variable name.
   type(value_object), intent(in) :: v    !< Value.

   call host%symbols%put(name, v)
   endsubroutine store_variable


   subroutine fetch_variable(host, name, v, found)
   !< The value of a variable an expression assigns, read when it runs (expression_host's `host_fetch`).
   class(script_object), intent(inout) :: host  !< Interpreter.
   character(len=*),   intent(in)  :: name  !< Variable name.
   type(value_object), intent(out) :: v     !< Value.
   logical,            intent(out) :: found !< A variable of that name.

   v = value_object()
   found = .false.
   call host%symbols%get(name, v, found)
   endsubroutine fetch_variable


   subroutine store_element(host, name, i, v, ok)
   !< An array element assigned by an expression (expression_host's `host_element_store`), `(A[$0+1] = $2)`: the
   !< element set, `ok` false if out of range.
   class(script_object), intent(inout) :: host !< Interpreter.
   character(len=*),   intent(in)  :: name !< Array name.
   integer(I8P),       intent(in)  :: i    !< Element.
   type(value_object), intent(in)  :: v    !< Value.
   logical,            intent(out) :: ok   !< Stored.

   ok = .false.
   call host%symbols%set_element(name, i, v, ok)
   endsubroutine store_element


   subroutine fetch_element(host, name, i, v, found, set)
   !< An array element read when an expression runs that assigns elements of it (expression_host's
   !< `host_element_fetch`).
   class(script_object), intent(inout) :: host  !< Interpreter.
   character(len=*),   intent(in)  :: name  !< Array name.
   integer(I8P),       intent(in)  :: i     !< Element.
   type(value_object), intent(out) :: v     !< Value.
   logical,            intent(out) :: found !< In range.
   logical,            intent(out) :: set   !< With a value.

   v = value_object()
   found = .false.
   set = .false.
   call host%symbols%get_element(name, i, v, found, set)
   endsubroutine fetch_element


   subroutine fetch_voxel(host, p, v, found)
   !< The active voxel grid at `p` (expression_host's `host_voxel`, gnuplot's voxel()): NaN out of its ranges, `found`
   !< false if no grid is active or its ranges are not set yet.
   class(script_object), intent(inout) :: host  !< Interpreter.
   real(R8P), intent(in)  :: p(3)  !< Point.
   real(R8P), intent(out) :: v     !< Value.
   logical,   intent(out) :: found !< A grid is active.

   v = 0.0_R8P
   found = .false.
   if (host%vgrid_active < 1_I4P) return
   associate(g => host%vgrids(host%vgrid_active))
      if (.not. all(g%ranged)) return
      found = .true.
      v = g%lookup(p)
   endassociate
   endsubroutine fetch_voxel


   subroutine palette_value(host, z, v)
   !< gnuplot 6.0's palette(z) (expression_host's `host_palette`): the packed 24-bit color of `z` in the current panel's
   !< palette over its color axis as it stood when the statement began (the last plot's, -10 to 10 before any).
   class(script_object), intent(inout) :: host !< Interpreter.
   real(R8P),            intent(in)    :: z    !< Value.
   real(R8P),            intent(out)   :: v    !< Packed color.
   type(palette_object)                :: p    !< Default palette, before any panel.

   if (allocated(host%figure%panels)) then
      v = palette_packed(host%figure%panels(host%figure%current)%palette, host%palette_cb, host%palette_log, z)
   else
      v = palette_packed(p, host%palette_cb, host%palette_log, z)
   endif
   endsubroutine palette_value

   subroutine dispatch_scene_block(statement, iostat, iomsg)
   !< Dispatch a `scene { ... }` declarative 3D rendering block without pulling `foresight_render3d` into module scope.
   use foresight_scene_dsl, only : run_scene_dsl
   character(len=*),              intent(in)  :: statement !< Raw statement text.
   integer(I4P),                  intent(out) :: iostat    !< Status code.
   character(len=:), allocatable, intent(out) :: iomsg     !< Error diagnostic.

   call run_scene_dsl(statement, iostat, iomsg)
   endsubroutine dispatch_scene_block

   subroutine dispatch_scene_grid_block(statement, iostat, iomsg)
   !< Dispatch a `scene_grid { ... }` multi-view 3D plate block to `foresight_scene_dsl::run_scene_grid_dsl`.
   use foresight_scene_dsl, only : run_scene_grid_dsl
   character(len=*),              intent(in)  :: statement !< Raw statement text.
   integer(I4P),                  intent(out) :: iostat    !< Status code.
   character(len=:), allocatable, intent(out) :: iomsg     !< Error diagnostic.

   call run_scene_grid_dsl(statement, iostat, iomsg)
   endsubroutine dispatch_scene_grid_block

   subroutine dispatch_temporal_cmd(statement, iostat, iomsg)
   !< Dispatch a `temporal psd|coherence|stats|pod|spod|dmd ...` statement to `foresight_temporal` or `foresight_modal`.
   use foresight_modal, only : run_modal_command
   use foresight_temporal, only : run_temporal_command
   character(len=*),              intent(in)  :: statement !< Raw statement text.
   integer(I4P),                  intent(out) :: iostat    !< Status code.
   character(len=:), allocatable, intent(out) :: iomsg     !< Error diagnostic.
   integer(I4P)                               :: i, n, s, e, c
   character(len=16)                          :: sub

   n = len_trim(statement) ; i = 1_I4P
   do while (i <= n)
      if (statement(i:i) /= ' ' .and. statement(i:i) /= char(9)) exit
      i = i + 1_I4P
   enddo
   do while (i <= n)
      if (statement(i:i) == ' ' .or. statement(i:i) == char(9)) exit
      i = i + 1_I4P
   enddo
   do while (i <= n)
      if (statement(i:i) /= ' ' .and. statement(i:i) /= char(9)) exit
      i = i + 1_I4P
   enddo
   s = i
   do while (i <= n)
      if (statement(i:i) == ' ' .or. statement(i:i) == char(9)) exit
      i = i + 1_I4P
   enddo
   e = i - 1_I4P
   sub = ''
   if (e >= s) then
      do i = s, min(e, s + 15_I4P)
         c = iachar(statement(i:i))
         if (c >= iachar('A') .and. c <= iachar('Z')) c = c + 32_I4P
         sub(i - s + 1_I4P:i - s + 1_I4P) = achar(c)
      enddo
   endif
   select case (trim(sub))
   case ('spod', 'spod_snapshots', 'dmd', 'dmd_snapshots')
      call run_modal_command(statement, iostat, iomsg)
   case default
      call run_temporal_command(statement, iostat, iomsg)
   endselect
   endsubroutine dispatch_temporal_cmd

endmodule foresight_script
