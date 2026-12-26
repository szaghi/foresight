!< foresight_script_commands, stats, fit, print, call, test, watch, table, array and reset commands.
module foresight_script_commands
!< foresight_script_commands, stats, fit, print, call, test, watch, table, array and reset commands.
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
use foresight_script_binary, only : mesh_items

implicit none
private
public :: stats_command
public :: print_command
public :: fit_command
public :: names_variable
public :: script_model_values
public :: script_model_slopes
public :: call_command
public :: test_palette
public :: test_terminal
public :: keep_settings
public :: show_watchpoints
public :: pause_command
public :: reset_command
public :: array_command
public :: exit_command

type, extends(fit_model) :: script_model
   !< A `fit` model: a user expression of x whose parameters are user variables, set and the expression compiled again
   !< for each parameter vector (a user variable is a constant of a compiled expression).
   character(len=:), allocatable  :: text     !< Model expression.
   character(len=32), allocatable :: names(:) !< Parameter names.
   real(R8P), allocatable         :: x(:)     !< Abscissae.
   logical                        :: degrees = .false. !< Angles in degrees.
   type(symbols_object)           :: symbols  !< User variables and functions, a copy of the script's.
   class(expression_host), pointer :: host => null() !< The script fitting, the host of the model's expressions (its
                                                     !< function blocks, the variables they assign) during the fit.
   real(R8P), allocatable         :: xs(:,:)  !< Independent variables of each point (point, variable), several.
   character(len=:), allocatable  :: vars     !< Their names, blank separated (columns 1, 2, ... of a row).
   contains
      procedure, pass(self) :: values => script_model_values !< Values at the abscissae.
      procedure, pass(self) :: slopes => script_model_slopes !< Slopes at the abscissae (`xyerrors`).
endtype script_model


contains
   recursive subroutine stats_command(self, tokens, iostat, iomsg)
   !< gnuplot `stats [[xmin:xmax] [[ymin:ymax]]] FILE [using N[:M]] [index N] [every ...] [name "P"] [output|nooutput]`:
   !< foresight_stats on the column (or the pair) as STATS_* variables (P_* with a name); the records with an undefined
   !< used value are invalid, those outside the ranges out of range. Silent unless `output`, unlike gnuplot: the report
   !< then goes where `print` writes (gnuplot's screen layout on the standard error or output, its name-tab-value lines
   !< in a `set print` file).
   class(script_state),          intent(inout) :: self      !< Interpreter.
   type(token_object),            intent(in)    :: tokens(:) !< Tokens after `stats`.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   character(len=*), parameter :: BASES(52) = [character(len=13) :: 'records', 'invalid', 'headers', 'blank', 'blocks', &
      'outofrange', 'columns', 'mean', 'stddev', 'ssd', 'skewness', 'kurtosis', 'adev', 'mean_err', 'stddev_err', &
      'skewness_err', 'kurtosis_err', 'sum', 'sumsq', 'min', 'max', 'median', 'lo_quartile', 'up_quartile', 'index_min', &
      'index_max', 'slope', 'intercept', 'slope_err', 'intercept_err', 'correlation', 'sumxy', 'pos_min_y', 'pos_max_y', &
      'mean_x', 'mean_y', 'stddev_x', 'stddev_y', 'ssd_x', 'ssd_y', 'min_x', 'min_y', 'max_x', 'max_y', 'sum_x', 'sum_y', &
      'sumsq_x', 'sumsq_y', 'median_x', 'median_y', 'index_min_x', 'index_min_y'] !< Variables cleared first (gnuplot's).
   type(token_object), allocatable              :: items(:)  !< Tokens, the mesh as data in memory.
   type(datafile_object)                        :: data      !< Data file.
   type(expression_object), allocatable         :: fields(:) !< `using` fields.
   type(stats_result)                           :: r         !< Statistics.
   type(expression_object)                      :: point     !< The point number field.
   character(len=:), allocatable                :: file      !< Data file name.
   character(len=:), allocatable                :: spec      !< `using` as written.
   character(len=:), allocatable                :: word      !< Current word.
   character(len=:), allocatable                :: prefix    !< Variable prefix.
   real(R8P), allocatable                       :: values(:,:) !< `using` values.
   real(R8P), allocatable                       :: x(:)      !< First column kept.
   real(R8P), allocatable                       :: y(:)      !< Column (or second) kept.
   logical, allocatable                         :: keep(:)   !< Records kept.
   real(R8P)                                    :: ranges(2, 2) !< x and y ranges.
   logical                                      :: limited(2, 2) !< Range ends given.
   logical                                      :: output    !< Report requested.
   logical                                      :: found     !< The file exists.
   logical                                      :: two       !< Two columns.
   logical                                      :: texts     !< The cell texts are read (`strcol`).
   logical                                      :: is_matrix !< `matrix`: the values of a matrix.
   integer(I4P)                                 :: msize(2)  !< Columns and rows of the (sub)matrix.
   integer(I4P)                                 :: nranges   !< Ranges given.
   integer(I4P)                                 :: set_index !< Dataset, -1 for all.
   integer(I4P)                                 :: every(6)  !< `every` fields.
   integer(I4P)                                 :: skip      !< First lines of the file not read (`skip N`).
   integer(I4P)                                 :: i         !< Token counter.
   integer(I4P)                                 :: k         !< Counter.
   integer(I4P)                                 :: unit      !< Report unit.

   iostat = 0_I4P
   iomsg = ''
   ranges = 0.0_R8P
   limited = .false.
   nranges = 0_I4P
   i = 1_I4P
   do while (i <= size(tokens, kind=I4P))
      if (tokens(i)%kind /= TOKEN_RANGE) exit
      nranges = nranges + 1_I4P
      if (nranges > 2_I4P) then
         call fail('stats: at most two ranges, [x] and [y]', iostat, iomsg)
         return
      endif
      call stats_range(tokens(i)%text, nranges)
      if (iostat /= 0_I4P) return
      i = i + 1_I4P
   enddo
   if (i > size(tokens, kind=I4P)) then
      call fail('stats: a data file is expected', iostat, iomsg)
      return
   endif
   if (has_mesh(tokens(i:))) then
      ! a field of a simulation: its values, data in memory
      call mesh_items(self, tokens, .true., items, iostat, iomsg)
      if (iostat == 0_I4P) call stats_command(self, items, iostat, iomsg)
      if (iostat /= 0_I4P .and. index(iomsg, 'stats: ') /= 1) iomsg = 'stats: '//iomsg
      return
   endif
   if (index(tokens(i)%text, MESH_DATA) == 1) then
      file = tokens(i)%text
   elseif (.not. string_expression(self, tokens, i, file, iostat, iomsg)) then
      iomsg = 'stats: '//iomsg
      return
   endif
   if (len(file) == 0) file = self%previous_file
   spec = ''
   set_index = -1_I4P
   every = [1_I4P, 1_I4P, 0_I4P, 0_I4P, -1_I4P, -1_I4P]
   skip = 0_I4P
   is_matrix = .false.
   msize = 0_I4P
   prefix = 'STATS_'
   output = .false.
   i = i + 1_I4P
   do while (i <= size(tokens, kind=I4P))
      word = tokens(i)%text
      if (keyword(word, 'using', 1_I4P)) then
         if (.not. next_word(tokens, i, spec, iostat, iomsg)) return
         call parse_using(spec, fields, iostat, iomsg, self%figure%panels(self%figure%current)%degrees, self%symbols, host=self)
         if (iostat /= 0_I4P) return
      elseif (keyword(word, 'index', 1_I4P)) then
         if (.not. next_integer(tokens, i, set_index, iostat, iomsg, self%symbols, host=self)) return
      elseif (keyword(word, 'every', 2_I4P)) then
         if (.not. next_word(tokens, i, word, iostat, iomsg)) return
         call parse_every(word, every, iostat, iomsg, self%symbols, host=self)
         if (iostat /= 0_I4P) return
      elseif (word == 'skip') then
         ! gnuplot's `skip N`: the first N lines of the file not read
         if (.not. next_integer(tokens, i, skip, iostat, iomsg, self%symbols, host=self)) return
      elseif (keyword(word, 'matrix', 3_I4P)) then
         ! the values of a matrix (every: columns, rows), as one column
         is_matrix = .true.
      elseif (word == 'name' .or. keyword(word, 'prefix', 3_I4P)) then
         i = i + 1_I4P
         if (i > size(tokens, kind=I4P)) then
            call fail('stats: name "prefix" expected', iostat, iomsg)
            return
         endif
         if (.not. string_expression(self, tokens, i, prefix, iostat, iomsg)) then
            iomsg = 'stats: name: '//iomsg
            return
         endif
         if (len(prefix) == 0 .or. scan(prefix(1:1), '0123456789') > 0 .or. &
             verify(prefix, UNAME_CHARS) > 0) then
            call fail('stats: illegal prefix "'//prefix//'"', iostat, iomsg)
            return
         endif
         if (prefix(len(prefix):len(prefix)) /= '_') prefix = prefix//'_'
      elseif (keyword(word, 'output', 3_I4P)) then
         output = .true.
      elseif (keyword(word, 'nooutput', 5_I4P)) then
         output = .false.
      else
         call fail('stats: unsupported option "'//word//'" (using, index, every, name, output, nooutput)', iostat, iomsg)
         return
      endif
      i = i + 1_I4P
   enddo
   ! a missing file is not an error, as gnuplot's (a script may test for it): the variables are left as they are
   found = is_datablock(file) .or. self%symbols%is_array(file)
   if (.not. found) inquire(file=file, exist=found)
   if (.not. found) then
      if (output) write(error_unit, '(A)') 'Cannot find or open file "'//file//'"'
      return
   endif
   texts = .false.
   if (allocated(fields)) texts = any(fields%uses_text())
   call load_data(self, data, file, iostat, iomsg, keep_text=texts, skip=skip)
   if (iostat /= 0_I4P) then
      iomsg = 'stats: '//iomsg
      return
   endif
   self%previous_file = file
   if (is_matrix .and. allocated(fields)) then
      call fail('stats: a matrix takes no using', iostat, iomsg)
      return
   endif
   if (is_matrix) fields = plain_columns([1_I4P])
   if (.not. allocated(fields) .and. self%symbols%is_array(file)) then
      ! an array: its values, as gnuplot's
      call parse_using('2', fields, iostat, iomsg, self%figure%panels(self%figure%current)%degrees, self%symbols, host=self)
      if (iostat /= 0_I4P) return
   endif
   if (.not. allocated(fields)) then
      ! gnuplot: the first two columns if the first data line has both, else the first
      if (data%nrows > 0_I4P) then
         if (data%first(2) - data%first(1) >= 2_I4P) then
            fields = plain_columns([1_I4P, 2_I4P])
         else
            fields = plain_columns([1_I4P])
         endif
      else
         fields = plain_columns([1_I4P])
      endif
   endif
   if (size(fields) > 2) then
      call fail('stats: using N or N:M (one or two columns)', iostat, iomsg)
      return
   endif
   two = size(fields) == 2
   ! the point number as a last field: NaN only on the rows the table inserts at block breaks, not records
   call point%set_column(0_I4P)
   call push(fields, point)
   if (is_matrix) then
      ! the values of the (sub)matrix row by row, as one column (the point number a last, finite, column)
      block
         real(R8P), allocatable        :: z(:,:)   !< Matrix.
         real(R8P), allocatable        :: sub(:,:) !< Submatrix.
         real(R8P), allocatable        :: cx(:)    !< Its column indices.
         real(R8P), allocatable        :: ry(:)    !< Its row indices.
         character(len=:), allocatable :: problem  !< Matrix problem.

         call data%matrix(set_index, z, problem)
         if (len(problem) > 0) then
            call fail('stats: '//problem//' in "'//file//'"', iostat, iomsg)
            return
         endif
         call matrix_every(z, every, sub, cx, ry)
         msize = [size(sub, 1, kind=I4P), size(sub, 2, kind=I4P)]
         allocate(values(size(sub), 2))
         values(:, 1) = reshape(sub, [size(sub)])
         values(:, 2) = 0.0_R8P
      endblock
   else
      call data%table(fields, set_index, every, values, header=any(fields%name_count() > 0_I4P) .or. &
                      self%column_headers .or. data%header_row, host=self)
   endif
   ! the variables of an earlier stats with this prefix are forgotten first, as gnuplot
   do k = 1_I4P, size(BASES, kind=I4P)
      call self%symbols%remove(prefix//trim(BASES(k)))
   enddo
   do k = 1_I4P, size(BASES, kind=I4P)
      call self%symbols%remove(prefix//trim(BASES(k))//'_x')
      call self%symbols%remove(prefix//trim(BASES(k))//'_y')
   enddo
   allocate(keep(size(values, 1)))
   r%invalid = 0_I4P
   r%outofrange = 0_I4P
   do k = 1_I4P, size(values, 1, kind=I4P)
      keep(k) = .false.
      if (.not. ieee_is_finite(values(k, size(values, 2)))) cycle
      keep(k) = all(ieee_is_finite(values(k, 1:size(values, 2) - 1)))
      if (.not. keep(k)) then
         r%invalid = r%invalid + 1_I4P
         cycle
      endif
      if (two) then
         keep(k) = inside(values(k, 1), 1_I4P) .and. inside(values(k, 2), 2_I4P)
      else
         keep(k) = inside(values(k, 1), 2_I4P)
      endif
      if (.not. keep(k)) r%outofrange = r%outofrange + 1_I4P
   enddo
   if (count(keep) == 0) then
      ! gnuplot: a warning, no variables
      return
   endif
   if (two) then
      x = pack(values(:, 1), keep)
      y = pack(values(:, 2), keep)
      block
         type(stats_result) :: pair !< Pair statistics.

         pair = stats(x, y)
         call copy_counts(pair)
      endblock
   else
      y = pack(values(:, 1), keep)
      block
         type(stats_result) :: single !< Column statistics.

         single = stats(y)
         call copy_counts(single)
      endblock
   endif
   call file_counts
   call set_int('records', r%records)
   call set_int('invalid', r%invalid)
   call set_int('headers', r%headers)
   call set_int('blank', r%blank)
   call set_int('blocks', r%blocks)
   call set_int('outofrange', r%outofrange)
   call set_int('columns', r%columns)
   if (two) then
      call set_column(r%x, '_x')
      call set_column(r%y, '_y')
      call set_real('slope', r%slope)
      call set_real('intercept', r%intercept)
      call set_real('slope_err', r%slope_err)
      call set_real('intercept_err', r%intercept_err)
      call set_real('correlation', r%correlation)
      call set_real('sumxy', r%sumxy)
      call set_real('pos_min_y', r%pos_min_y)
      call set_real('pos_max_y', r%pos_max_y)
   else
      call set_column(r%y, '')
   endif
   if (is_matrix) then
      ! gnuplot's matrix variables: its size, the place (from 0, in the submatrix) of the extremes, a record per value
      call set_int('records', count(keep))
      call set_int('columns', msize(1))
      call set_int('size_x', msize(1))
      call set_int('size_y', msize(2))
      block
         integer(I4P) :: at(2) !< First extreme, row by row.

         at = first_at(minval(values(:, 1), mask=keep))
         call set_int('index_min_x', at(1))
         call set_int('index_min_y', at(2))
         at = first_at(maxval(values(:, 1), mask=keep))
         call set_int('index_max_x', at(1))
         call set_int('index_max_y', at(2))
      endblock
   endif
   if (.not. output) return
   select case (self%print_file)
   case ('')
      call stats_report(r, int(error_unit, I4P), .true.)
   case ('-')
      call stats_report(r, int(output_unit, I4P), .true.)
   case default
      open(newunit=unit, file=self%print_file, position='append', action='write', iostat=iostat)
      if (iostat /= 0_I4P) then
         call fail('stats: cannot write "'//self%print_file//'"', iostat, iomsg)
         return
      endif
      call stats_report(r, unit, .false.)
      close(unit)
   endselect
   contains
      function first_at(v) result(at)
      !< Column and row (from 0) of the first value `v` of the submatrix read row by row.
      real(R8P), intent(in) :: v     !< Value.
      integer(I4P)          :: at(2) !< Column, row.
      integer(I4P)          :: k     !< Value counter.

      at = 0_I4P
      do k = 1_I4P, size(values, 1, kind=I4P)
         if (.not. keep(k)) cycle
         if (values(k, 1) == v) then
            at = [mod(k - 1_I4P, max(1_I4P, msize(1))), (k - 1_I4P) / max(1_I4P, msize(1))]
            return
         endif
      enddo
      endfunction first_at

      subroutine stats_range(text, n)
      !< Range `n` (1 x, 2 y) of the text `min:max`, either end empty or `*` for none.
      character(len=*), intent(in) :: text  !< Range text.
      integer(I4P),     intent(in) :: n     !< Axis.
      integer(I4P)                 :: colon !< Separator.
      integer(I4P)                 :: e     !< End.
      character(len=:), allocatable :: part !< One end.

      colon = index(text, ':', kind=I4P)
      if (colon == 0_I4P) then
         call fail('stats: a range is [min:max]', iostat, iomsg)
         return
      endif
      do e = 1_I4P, 2_I4P
         if (e == 1_I4P) then
            part = trim(adjustl(text(1:colon - 1_I4P)))
         else
            part = trim(adjustl(text(colon + 1_I4P:)))
         endif
         if (len(part) == 0 .or. part == '*') cycle
         call self%symbols%constant(part, ranges(e, n), iostat, iomsg, &
                                    degrees=self%figure%panels(self%figure%current)%degrees, host=self)
         if (iostat /= 0_I4P) then
            iomsg = 'stats: range: '//iomsg
            return
         endif
         limited(e, n) = .true.
      enddo
      endsubroutine stats_range

      function inside(v, n) result(yes)
      !< Whether `v` lies in range `n`, as gnuplot's validate_data (each end only if given).
      real(R8P),    intent(in) :: v   !< Value.
      integer(I4P), intent(in) :: n   !< Axis.
      logical                  :: yes !< Inside.

      yes = .true.
      if (limited(1, n)) yes = v >= ranges(1, n)
      if (limited(2, n) .and. yes) yes = v <= ranges(2, n)
      endfunction inside

      subroutine copy_counts(computed)
      !< `r` from the computed statistics, the counts found here kept.
      type(stats_result), intent(in) :: computed !< Statistics of the kept records.
      integer(I4P)                   :: counts(2) !< Invalid and out of range.

      counts = [r%invalid, r%outofrange]
      r = computed
      r%invalid = counts(1)
      r%outofrange = counts(2)
      endsubroutine copy_counts

      subroutine file_counts
      !< Blank lines and blocks of the file or datablock (a block ends at two blank lines), header records, columns:
      !< gnuplot's.
      character(len=:), allocatable :: text    !< File or datablock content, lines ended by new lines.
      character(len=:), allocatable :: one     !< One line.
      character(len=256)            :: line    !< One line read.
      integer(I4P)                  :: u       !< Unit.
      integer(I4P)                  :: ios     !< Status.
      integer(I4P)                  :: run     !< Consecutive blank lines.
      integer(I4P)                  :: doubles !< Second blank lines.
      integer(I4P)                  :: cut     !< End of a line.
      logical                       :: found   !< Datablock defined.

      r%blank = 0_I4P
      doubles = 0_I4P
      run = 0_I4P
      text = ''
      if (is_datablock(file)) then
         call self%symbols%string_of(file, text, found)
         if (.not. found) text = ''
      elseif (.not. self%symbols%is_array(file)) then
         ! status old: an open for reading must not create the file (nvfortran creates it otherwise)
         open(newunit=u, file=file, status='old', action='read', iostat=ios)
         if (ios == 0_I4P) then
            do
               read(u, '(A)', iostat=ios) line
               if (ios /= 0_I4P) exit
               text = text//trim(line)//new_line('a')
            enddo
            close(u)
         endif
      endif
      do while (len(text) > 0)
         cut = index(text, new_line('a'), kind=I4P)
         if (cut == 0_I4P) cut = len(text, kind=I4P) + 1_I4P
         one = text(1:cut - 1_I4P)
         text = text(min(cut + 1_I4P, len(text, kind=I4P) + 1_I4P):)
         if (len_trim(adjustl(one)) == 0 .or. one == achar(13)) then
            r%blank = r%blank + 1_I4P
            run = run + 1_I4P
            if (run == 2_I4P) doubles = doubles + 1_I4P
         else
            run = 0_I4P
         endif
      enddo
      r%blocks = doubles + 1_I4P
      r%headers = merge(1_I4P, 0_I4P, any(fields%name_count() > 0_I4P))
      r%columns = 0_I4P
      if (data%nrows > 0_I4P) r%columns = data%first(2) - data%first(1)
      endsubroutine file_counts

      subroutine set_int(base, v)
      !< Set the integer variable prefix//base.
      character(len=*), intent(in) :: base !< Name after the prefix.
      integer(I4P),     intent(in) :: v    !< Value.

      call self%symbols%set_value(prefix//base, real(v, R8P), .true.)
      endsubroutine set_int

      subroutine set_real(base, v)
      !< Set the real variable prefix//base.
      character(len=*), intent(in) :: base !< Name after the prefix.
      real(R8P),        intent(in) :: v    !< Value.

      call self%symbols%set_value(prefix//base, v, .false.)
      endsubroutine set_real

      subroutine set_column(s, suffix)
      !< The variables of one column, gnuplot's names with `suffix` (`_x`, `_y` or none).
      type(stats_column), intent(in) :: s      !< Column statistics.
      character(len=*),   intent(in) :: suffix !< Suffix.

      call set_real('mean'//suffix, s%mean)
      call set_real('stddev'//suffix, s%stddev)
      call set_real('ssd'//suffix, s%ssd)
      call set_real('skewness'//suffix, s%skewness)
      call set_real('kurtosis'//suffix, s%kurtosis)
      call set_real('adev'//suffix, s%adev)
      call set_real('mean_err'//suffix, s%mean_err)
      call set_real('stddev_err'//suffix, s%stddev_err)
      call set_real('skewness_err'//suffix, s%skewness_err)
      call set_real('kurtosis_err'//suffix, s%kurtosis_err)
      call set_real('sum'//suffix, s%sum)
      call set_real('sumsq'//suffix, s%sumsq)
      call set_real('min'//suffix, s%min)
      call set_real('max'//suffix, s%max)
      call set_real('median'//suffix, s%median)
      call set_real('lo_quartile'//suffix, s%lo_quartile)
      call set_real('up_quartile'//suffix, s%up_quartile)
      call set_int('index_min'//suffix, s%index_min)
      call set_int('index_max'//suffix, s%index_max)
      endsubroutine set_column
   endsubroutine stats_command


   subroutine print_command(self, text, iostat, iomsg)
   !< gnuplot `print EXPRESSION, ...`: the values (strings as they are, numbers as gnuplot shows them) separated by a
   !< blank, on one line of the standard error, or where `set print` sends it.
   class(script_state),          intent(inout) :: self      !< Interpreter.
   character(len=*),              intent(in)    :: text      !< Text after `print`.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   type(token_object), allocatable              :: parts(:)  !< Expressions.
   character(len=:), allocatable                :: line      !< Printed line.
   character(len=:), allocatable                :: value     !< One value.
   integer(I4P)                                 :: k         !< Counter.
   integer(I4P)                                 :: unit      !< Output unit.
   logical                                      :: is_string !< A string value.
   type(value_list)                             :: elements  !< An array's elements.
   logical                                      :: listed    !< An array or a slice.

   iostat = 0_I4P
   iomsg = ''
   line = ''
   ! a datablock: its lines, then an empty one, as gnuplot
   if (is_datablock(trim(adjustl(text)))) then
      block
         logical :: found !< Datablock found.

         call self%symbols%string_of(trim(adjustl(text)), line, found)
         if (.not. found) then
            call fail('print: no datablock '//trim(adjustl(text)), iostat, iomsg)
            return
         endif
         ! a function block: its head, then its lines, as gnuplot
         if (self%symbols%is_block(trim(adjustl(text)))) line = 'function '//trim(adjustl(text))//'( )'//new_line('a')//line
      endblock
      if (len(line) > 0) then
         if (line(len(line):len(line)) == new_line('a')) line = line(1:len(line) - 1)
      endif
      line = line//new_line('a')
   else
   call split_arguments(text, parts)
   if (size(parts) == 0) then
      call fail('print: an expression is expected', iostat, iomsg)
      return
   endif
   do k = 1_I4P, size(parts, kind=I4P)
      if (len_trim(parts(k)%text) == 0) then
         call fail('print: an expression is expected', iostat, iomsg)
         return
      endif
      ! an array or a slice of one prints as gnuplot's [1,2,"x"]
      call self%symbols%array_value(parts(k)%text, elements, listed, iostat, iomsg, &
                                    degrees=self%figure%panels(self%figure%current)%degrees, host=self)
      if (iostat == 0_I4P .and. listed) then
         value = list_text(elements)
      elseif (iostat == 0_I4P) then
         call self%symbols%text_of(parts(k)%text, value, is_string, iostat, iomsg, &
                                   degrees=self%figure%panels(self%figure%current)%degrees, host=self)
      endif
      if (iostat /= 0_I4P) then
         iomsg = 'print: '//iomsg
         return
      endif
      if (k > 1_I4P) line = line//' '
      line = line//value
   enddo
   endif
   select case (self%print_file)
   case ('')
      write(error_unit, '(A)') line
   case ('-')
      write(output_unit, '(A)') line
   case default
      if (is_datablock(self%print_file)) then
         ! a line of the datablock (undefined since set print: a new one)
         block
            character(len=:), allocatable :: text  !< Datablock lines.
            logical                       :: found !< Datablock defined.

            call self%symbols%string_of(self%print_file, text, found)
            if (.not. found) text = ''
            call self%symbols%set_string(self%print_file, text//line//new_line('a'))
         endblock
         return
      endif
      open(newunit=unit, file=self%print_file, position='append', action='write', iostat=iostat)
      if (iostat /= 0_I4P) then
         call fail('print: cannot write "'//self%print_file//'"', iostat, iomsg)
         return
      endif
      write(unit, '(A)') line
      close(unit)
   endselect
   endsubroutine print_command


   subroutine fit_command(self, tokens, statement, iostat, iomsg)
   !< gnuplot `fit [[min:max]] EXPRESSION 'file' [using X:Y[:ERR]] [index N] [every ...] [yerrors|unitweights]
   !< via P1, P2, ...`: the parameters (user variables; an undefined one starts at 1) fitted by foresight_fit, then
   !< set to the result, with `P_err` (`set fit errorvariables`) and FIT_NDF, FIT_WSSR, FIT_STDFIT, FIT_P, FIT_NITER,
   !< FIT_CONVERGED. The report goes to the standard error with `set fit results|brief`, to a file with `set fit
   !< logfile`; silent by default. On failure the parameters keep their values.
   class(script_state),          intent(inout), target :: self !< Interpreter (the host of the model).
   type(token_object),            intent(in)    :: tokens(:) !< Tokens after `fit`.
   character(len=*),              intent(in)    :: statement !< The whole statement.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   type(datafile_object)                        :: data      !< Data file.
   type(expression_object), allocatable         :: fields(:) !< `using` fields.
   type(expression_object)                      :: model     !< Compiled model.
   type(fit_result)                             :: result    !< Fit outcome.
   type(fit_settings)                           :: options   !< Fit options.
   type(script_model)                           :: fitted    !< Model fitted.
   character(len=:), allocatable                :: text      !< Model expression.
   character(len=:), allocatable                :: file      !< Data file name.
   character(len=:), allocatable                :: spec      !< `using` as written.
   character(len=:), allocatable                :: word      !< Current word.
   character(len=32), allocatable               :: names(:)  !< Parameter names.
   character(len=32), allocatable               :: kept(:)   !< Names grown (through a temporary).
   real(R8P), allocatable                       :: values(:,:) !< `using` values.
   real(R8P), allocatable                       :: x(:)      !< Abscissae.
   real(R8P), allocatable                       :: z(:)      !< Data.
   real(R8P), allocatable                       :: err(:)    !< Errors of the data.
   real(R8P), allocatable                       :: xerr(:)   !< Errors of the abscissae (`xyerrors`).
   real(R8P), allocatable                       :: start(:)  !< Initial parameters.
   logical, allocatable                         :: use(:)    !< Points fitted.
   real(R8P)                                    :: range(2, 13) !< Ranges of the variables, then of the data, inline.
   logical                                      :: limited(2, 13) !< Their ends given.
   integer(I4P)                                 :: nranges   !< Ranges given.
   integer(I4P)                                 :: nvar      !< Independent variables.
   character(len=:), allocatable                :: vars      !< Their names, blank separated.
   real(R8P)                                    :: v         !< Number.
   logical                                      :: found     !< Variable found.
   logical                                      :: weighted  !< Errors given.
   logical                                      :: unit      !< `unitweights` given.
   logical                                      :: xyerr     !< `xyerrors` given.
   integer(I4P)                                 :: set_index !< Dataset, -1 for all.
   integer(I4P)                                 :: every(6)  !< `every` fields.
   integer(I4P)                                 :: skip      !< First lines of the file not read (`skip N`).
   integer(I4P)                                 :: i         !< Token counter.
   integer(I4P)                                 :: k         !< Counter.
   integer(I4P)                                 :: colon     !< Range separator.
   integer(I4P)                                 :: first     !< First token of the model.

   iostat = 0_I4P
   iomsg = ''
   i = 1_I4P
   if (size(tokens) == 0) then
      call fail('fit: a function, a data file and via are expected', iostat, iomsg)
      return
   endif
   ! the ranges of the independent variables in order, then of the data (gnuplot's): [min:max], [] or `*` none
   nranges = 0_I4P
   limited = .false.
   range = 0.0_R8P
   do while (i <= size(tokens, kind=I4P))
      if (tokens(i)%kind /= TOKEN_RANGE) exit
      nranges = nranges + 1_I4P
      if (nranges > 13_I4P) then
         call fail('fit: at most 13 ranges (12 variables and the data)', iostat, iomsg)
         return
      endif
      if (len_trim(tokens(i)%text) > 0) then
         colon = index(tokens(i)%text, ':', kind=I4P)
         if (colon == 0_I4P .or. index(tokens(i)%text, '=') > 0) then
            call fail('fit: a range is [min:max]', iostat, iomsg)
            return
         endif
         do k = 1_I4P, 2_I4P
            if (k == 1_I4P) then
               word = trim(adjustl(tokens(i)%text(1:colon - 1_I4P)))
            else
               word = trim(adjustl(tokens(i)%text(colon + 1_I4P:)))
            endif
            if (len(word) == 0 .or. word == '*') cycle
            call self%symbols%constant(word, range(k, nranges), iostat, iomsg, host=self)
            if (iostat /= 0_I4P) then
               iomsg = 'fit: range: '//iomsg
               return
            endif
            limited(k, nranges) = .true.
         enddo
      endif
      i = i + 1_I4P
   enddo
   ! the model: the text up to the data file name
   first = i
   do while (i <= size(tokens, kind=I4P))
      if (tokens(i)%kind == TOKEN_STRING) exit
      if (is_datablock(tokens(i)%text)) exit
      ! an array, as gnuplot's `fit f(x) A using 1:2 via a` (its element A[i] is the model's)
      if (i > first .and. tokens(i)%kind == TOKEN_WORD .and. self%symbols%is_array(tokens(i)%text)) then
         if (i == size(tokens, kind=I4P)) exit
         if (is_word(tokens(i + 1_I4P)%text, 'using u via index every')) exit
      endif
      i = i + 1_I4P
   enddo
   if (i > size(tokens, kind=I4P) .or. i == first) then
      call fail('fit: a function then a quoted data file (or a datablock, an array) are expected', iostat, iomsg)
      return
   endif
   text = trim(adjustl(statement(tokens(first)%first:tokens(i)%first - 1_I4P)))
   file = tokens(i)%text
   spec = ''
   set_index = -1_I4P
   every = [1_I4P, 1_I4P, 0_I4P, 0_I4P, -1_I4P, -1_I4P]
   skip = 0_I4P
   weighted = .false.
   unit = .false.
   xyerr = .false.
   allocate(names(0))
   i = i + 1_I4P
   do while (i <= size(tokens, kind=I4P))
      word = tokens(i)%text
      if (keyword(word, 'using', 1_I4P)) then
         if (.not. next_word(tokens, i, spec, iostat, iomsg)) return
         call parse_using(spec, fields, iostat, iomsg, self%figure%panels(self%figure%current)%degrees, self%symbols, host=self)
         if (iostat /= 0_I4P) return
      elseif (keyword(word, 'index', 1_I4P)) then
         if (.not. next_integer(tokens, i, set_index, iostat, iomsg, self%symbols, host=self)) return
      elseif (keyword(word, 'every', 2_I4P)) then
         if (.not. next_word(tokens, i, word, iostat, iomsg)) return
         call parse_every(word, every, iostat, iomsg, self%symbols, host=self)
         if (iostat /= 0_I4P) return
      elseif (word == 'skip') then
         ! gnuplot's `skip N`: the first N lines of the file not read
         if (.not. next_integer(tokens, i, skip, iostat, iomsg, self%symbols, host=self)) return
      elseif (is_word(word, 'yerr yerro yerror yerrors zerr zerro zerror zerrors')) then
         weighted = .true.
         unit = .false.
      elseif (is_word(word, 'xyerr xyerro xyerror xyerrors')) then
         ! x:z:sx:sz, the effective errors (gnuplot's effective variance)
         weighted = .true.
         unit = .false.
         xyerr = .true.
      elseif (word == 'unitweights') then
         weighted = .false.
         unit = .true.
      elseif (word == 'via') then
         i = i + 1_I4P
         do while (i <= size(tokens, kind=I4P))
            if (tokens(i)%kind == TOKEN_STRING) then
               ! gnuplot's parameter file: `NAME = VALUE` lines set the parameters, fitted unless `# FIXED`
               block
                  character(len=1024)           :: line  !< A line.
                  character(len=:), allocatable :: left  !< Before the comment.
                  integer(I4P)                  :: u     !< File unit.
                  integer(I4P)                  :: ios   !< Status.
                  integer(I4P)                  :: eq    !< Equal sign.
                  logical                       :: fixed !< `# FIXED`.

                  open(newunit=u, file=tokens(i)%text, status='old', action='read', iostat=ios)
                  if (ios /= 0_I4P) then
                     call fail('fit: cannot read the parameter file "'//tokens(i)%text//'"', iostat, iomsg)
                     return
                  endif
                  do
                     read(u, '(A)', iostat=ios) line
                     if (ios /= 0_I4P) exit
                     ! tabs as blanks
                     do eq = 1_I4P, len_trim(line, kind=I4P)
                        if (line(eq:eq) == achar(9)) line(eq:eq) = ' '
                     enddo
                     left = line
                     fixed = .false.
                     if (index(line, '#') > 0) then
                        left = line(1:index(line, '#') - 1)
                        fixed = index(line(index(line, '#'):), 'FIXED') > 0
                     endif
                     eq = index(left, '=', kind=I4P)
                     if (eq == 0_I4P) cycle
                     call self%symbols%assign(trim(adjustl(left(1:eq - 1_I4P))), trim(adjustl(left(eq + 1_I4P:))), &
                                              iostat, iomsg, host=self)
                     if (iostat /= 0_I4P) then
                        close(u)
                        iomsg = 'fit: parameter file "'//tokens(i)%text//'": '//iomsg
                        return
                     endif
                     if (fixed) cycle
                     allocate(kept(size(names) + 1))
                     kept(1:size(names)) = names
                     kept(size(kept)) = trim(adjustl(left(1:eq - 1_I4P)))
                     ! assignment, not move_alloc, in a block (nvfortran 26.9)
                     names = kept
                     deallocate(kept)
                  enddo
                  close(u)
               endblock
               i = i + 1_I4P
               cycle
            endif
            if (tokens(i)%kind == TOKEN_WORD) then
               allocate(kept(size(names) + 1))
               kept(1:size(names)) = names
               kept(size(kept)) = tokens(i)%text
               ! an array element, `via A[1], A[2]` (the index a range token)
               if (i < size(tokens, kind=I4P)) then
                  if (tokens(i + 1_I4P)%kind == TOKEN_RANGE) then
                     i = i + 1_I4P
                     kept(size(kept)) = trim(kept(size(kept)))//'['//trim(adjustl(tokens(i)%text))//']'
                  endif
               endif
               call move_alloc(kept, names)
            endif
            i = i + 1_I4P
         enddo
         exit
      else
         call fail('fit: unsupported option "'//word//'"', iostat, iomsg)
         return
      endif
      i = i + 1_I4P
   enddo
   if (size(names) == 0) then
      call fail('fit: via and the names of the parameters are expected', iostat, iomsg)
      return
   endif
   ! the data: the independent variables, the data and their errors (`using X:Z:S`, `using X:Y:Z:S`, ...; with
   ! unitweights no errors, `using X:Y:Z`), as gnuplot: 2 columns X:Z, more the last the errors unless unitweights
   if (.not. allocated(fields)) fields = plain_columns([1_I4P, 2_I4P])
   if (size(fields) == 1) then
      call fail('fit: using X:Z, X:Z:S, X:Y:Z:S, ... expected', iostat, iomsg)
      return
   endif
   ! the names of the variables: `set dummy` (all of them), then gnuplot's legacy order x y t u v beyond them
   vars = ' x y'
   if (len(self%dummy) > 0) vars = ' '//self%dummy//' y'
   if (allocated(self%dummies)) then
      if (len_trim(self%dummies) > 0) vars = self%dummies
   endif
   block
      character(len=1), parameter   :: LEGACY(5) = ['x', 'y', 't', 'u', 'v'] !< gnuplot's dummy_old_default.
      character(len=:), allocatable :: grown                                 !< The names grown (a temporary:
                                                                             !< nvfortran 26.9 corrupts a self-append).
      integer(I4P)                  :: j                                     !< Position.

      do j = word_count(vars) + 1_I4P, 5_I4P
         grown = vars//' '//LEGACY(j)
         vars = grown
      enddo
   endblock
   ! no error keyword (gnuplot's fit.c): errors in the last column when the variable that column would be is not in
   ! the function (version 4 syntax), else unit weights and every column but the last a variable
   if (size(fields) >= 3 .and. .not. unit .and. .not. weighted) &
      weighted = .not. names_variable(text, vars, size(fields, kind=I4P) - 1_I4P)
   nvar = size(fields, kind=I4P) - merge(2_I4P, 1_I4P, weighted)
   if (xyerr) then
      if (size(fields) /= 4) then
         call fail('fit: xyerrors needs exactly 4 columns, x:z:sx:sz', iostat, iomsg)
         return
      endif
      nvar = 1_I4P
   endif
   if (nvar < 1_I4P .or. nvar > 12_I4P) then
      call fail('fit: 1 to 12 independent variables, using X:Z[:S], X:Y:Z[:S], ...', iostat, iomsg)
      return
   endif
   if (nranges > nvar + 1_I4P) then
      call fail('fit: more ranges than variables and data', iostat, iomsg)
      return
   endif
   if (word_count(vars) < nvar) then
      call fail('fit: name the independent variables beyond the second with set dummy', iostat, iomsg)
      return
   endif
   call load_data(self, data, file, iostat, iomsg, keep_text=any(fields%uses_text()), skip=skip)
   if (iostat /= 0_I4P) then
      iomsg = 'fit: '//iomsg
      return
   endif
   call data%table(fields, set_index, every, values, header=any(fields%name_count() > 0_I4P) .or. self%column_headers &
                   .or. data%header_row, host=self)
   allocate(use(size(values, 1)))
   use = .true.
   do k = 1_I4P, nvar + 1_I4P + merge(1_I4P, 0_I4P, weighted)
      use = use .and. ieee_is_finite(values(:, k))
   enddo
   ! the ranges: of the variables, then of the data
   do i = 1_I4P, nranges
      do k = 1_I4P, size(use, kind=I4P)
         if (.not. use(k)) cycle
         if (limited(1, i)) use(k) = values(k, i) >= range(1, i)
         if (limited(2, i) .and. use(k)) use(k) = values(k, i) <= range(2, i)
      enddo
   enddo
   x = pack(values(:, 1), use)
   z = pack(values(:, nvar + 1_I4P), use)
   if (xyerr) then
      err = pack(values(:, 4), use)
      xerr = pack(values(:, 3), use)
   elseif (weighted) then
      err = pack(values(:, nvar + 2_I4P), use)
   else
      allocate(err(size(z)))
      err = 1.0_R8P
   endif
   ! the parameters: their values now, 1 if undefined (gnuplot)
   allocate(start(size(names)))
   do k = 1_I4P, size(names, kind=I4P)
      call get_parameter(self%symbols, trim(names(k)), v, found)
      if (.not. found) v = 1.0_R8P
      start(k) = v
      call set_parameter(self%symbols, trim(names(k)), v)
   enddo
   if (nvar == 1_I4P) then
      call model%compile(text, iostat, iomsg, variable=first_word(vars), &
                         degrees=self%figure%panels(self%figure%current)%degrees, symbols=self%symbols)
   else
      call model%compile(text, iostat, iomsg, degrees=self%figure%panels(self%figure%current)%degrees, &
                         symbols=self%symbols, sampled=vars)
   endif
   if (iostat /= 0_I4P) then
      iomsg = 'fit: '//iomsg
      return
   endif
   options = self%fit_options
   ! gnuplot's variables FIT_LIMIT and FIT_MAXITER, when defined
   call self%symbols%value_of('FIT_LIMIT', v, found)
   if (found) then
      if (v > 0.0_R8P) options%limit = v
   endif
   call self%symbols%value_of('FIT_MAXITER', v, found)
   if (found) then
      if (v >= 0.0_R8P) options%maxiter = nint(v, I4P)
   endif
   call self%symbols%set_value('FIT_CONVERGED', 0.0_R8P, .true.)
   fitted%text = text
   fitted%names = names
   fitted%x = x
   if (nvar == 1_I4P) then
      fitted%vars = first_word(vars)
   else
      fitted%vars = vars
      allocate(fitted%xs(size(x), nvar))
      do k = 1_I4P, nvar
         fitted%xs(:, k) = pack(values(:, k), use)
      enddo
   endif
   fitted%degrees = self%figure%panels(self%figure%current)%degrees
   fitted%symbols = self%symbols
   fitted%host => self
   if (xyerr) then
      call levenberg_marquardt(fitted, z, err, start, options, result, weighted, xerr=xerr)
   else
      call levenberg_marquardt(fitted, z, err, start, options, result, weighted)
   endif
   if (len(result%message) > 0) then
      do k = 1_I4P, size(names, kind=I4P)
         call set_parameter(self%symbols, trim(names(k)), start(k))
      enddo
   else
      do k = 1_I4P, size(names, kind=I4P)
         call set_parameter(self%symbols, trim(names(k)), result%params(k))
         if (self%fit_errorvariables .and. index(names(k), '[') == 0) &
            call self%symbols%set_value(trim(names(k))//'_err', result%errors(k), .false.)
      enddo
      call self%symbols%set_value('FIT_NDF', real(result%ndf, R8P), .true.)
      call self%symbols%set_value('FIT_WSSR', result%wssr, .false.)
      call self%symbols%set_value('FIT_STDFIT', result%stdfit, .false.)
      call self%symbols%set_value('FIT_P', result%p, .false.)
      call self%symbols%set_value('FIT_NITER', real(result%niter, R8P), .true.)
      call self%symbols%set_value('FIT_CONVERGED', merge(1.0_R8P, 0.0_R8P, result%converged), .true.)
      ! gnuplot's FIT_COV_A_B: the covariances of the parameters (the correlations times their errors)
      if (self%fit_covariancevariables .and. result%has_errors) then
         block
            integer(I4P) :: j !< Parameter counter.

            do k = 1_I4P, size(names, kind=I4P)
               if (index(names(k), '[') > 0) cycle
               do j = 1_I4P, size(names, kind=I4P)
                  if (index(names(j), '[') > 0) cycle
                  call self%symbols%set_value('FIT_COV_'//trim(names(k))//'_'//trim(names(j)), &
                                              result%correlation(k, j) * result%errors(k) * result%errors(j), .false.)
               enddo
            enddo
         endblock
      endif
   endif
   if (self%fit_verbosity /= 'quiet') call fit_report(result, names, '-', "'"//file//"'"//trim(' using '//spec), &
                                                      text, self%fit_verbosity == 'brief')
   if (len(self%fit_logfile) > 0) call fit_report(result, names, self%fit_logfile, &
                                                  "'"//file//"'"//trim(' using '//spec), text, .false.)
   if (len(result%message) > 0) call fail('fit: '//result%message, iostat, iomsg)
   endsubroutine fit_command


   pure function names_variable(model, names, k) result(yes)
   !< Whether the `k`-th of the blank separated `names` is a name in the `model` text (gnuplot's fit_dummy_var).
   !< A module procedure, not fit_command's: an internal one there and nvfortran 26.9 loses the via names (move_alloc).
   character(len=*), intent(in) :: model !< Fitted expression.
   character(len=*), intent(in) :: names !< Variable names.
   integer(I4P),     intent(in) :: k     !< Variable.
   logical                      :: yes   !< Used.
   character(len=:), allocatable :: rest !< Names left.
   character(len=:), allocatable :: left !< Names left, a temporary.
   character(len=:), allocatable :: name !< The k-th name.
   integer(I4P)                  :: j    !< Counter.
   integer(I4P)                  :: at   !< Occurrence.
   integer(I4P)                  :: from !< Search start.

   yes = .false.
   rest = adjustl(names)
   name = ''
   do j = 1_I4P, k
      if (len_trim(rest) == 0) return
      name = trim(first_word(rest))
      ! through a temporary (nvfortran 26.9 and self-referencing deferred-length assignments)
      left = adjustl(rest(len(name) + 1:))
      rest = left
   enddo
   from = 1_I4P
   do
      at = index(model(from:), name, kind=I4P)
      if (at == 0_I4P) return
      at = at + from - 1_I4P
      yes = .true.
      if (at > 1_I4P) yes = verify(model(at - 1_I4P:at - 1_I4P), UNAME_CHARS) /= 0
      if (at + len(name, kind=I4P) <= len(model, kind=I4P)) &
         yes = yes .and. verify(model(at + len(name, kind=I4P):at + len(name, kind=I4P)), UNAME_CHARS) /= 0
      if (yes) return
      from = at + 1_I4P
   enddo
   endfunction names_variable


   subroutine script_model_values(self, p, f, ok)
   !< The model at every abscissa, the parameters set as user variables of the model's own symbols.
   class(script_model), intent(inout) :: self !< Model.
   real(R8P),           intent(in)    :: p(:) !< Parameters.
   real(R8P),           intent(out)   :: f(:) !< Values.
   logical,             intent(out)   :: ok   !< All defined.
   type(expression_object)            :: e    !< Model at these parameters.
   character(len=:), allocatable      :: msg  !< Compilation message.
   integer(I4P)                       :: ios  !< Compilation status.
   integer(I4P)                       :: q    !< Counter.

   do q = 1_I4P, size(p, kind=I4P)
      call set_parameter(self%symbols, trim(self%names(q)), p(q))
   enddo
   if (allocated(self%xs)) then
      ! several independent variables: their names read the columns of a row of xs
      call e%compile(self%text, ios, msg, degrees=self%degrees, symbols=self%symbols, sampled=self%vars)
      ok = ios == 0_I4P
      if (.not. ok) return
      do q = 1_I4P, size(self%xs, 1, kind=I4P)
         f(q) = e%evaluate(self%xs(q, :), q - 1_I4P, real_part=.true., host=self%host)
      enddo
   else
      call e%compile(self%text, ios, msg, variable=self%vars, degrees=self%degrees, symbols=self%symbols)
      ok = ios == 0_I4P
      if (.not. ok) return
      do q = 1_I4P, size(self%x, kind=I4P)
         f(q) = e%value_at(self%x(q), real_part=.true., host=self%host)
      enddo
   endif
   ! a complex value counts by its real part, as gnuplot's fit
   ok = all(ieee_is_finite(f))
   endsubroutine script_model_values


   subroutine script_model_slopes(self, p, f, dfdx, ok)
   !< The slopes of the model (one variable) at every abscissa, gnuplot's calc_derivatives: one-sided, the step
   !< max(0.001 |x|, 8e-8 (|x| + 1e-8)).
   class(script_model), intent(inout) :: self    !< Model.
   real(R8P),           intent(in)    :: p(:)    !< Parameters.
   real(R8P),           intent(in)    :: f(:)    !< Model values.
   real(R8P),           intent(out)   :: dfdx(:) !< Slopes.
   logical,             intent(out)   :: ok      !< All defined.
   type(expression_object)            :: e       !< Model at these parameters.
   character(len=:), allocatable      :: msg     !< Compilation message.
   integer(I4P)                       :: ios     !< Compilation status.
   integer(I4P)                       :: q       !< Counter.
   real(R8P)                          :: h       !< Step.

   dfdx = 0.0_R8P
   ok = .false.
   if (.not. allocated(self%x)) return
   do q = 1_I4P, size(p, kind=I4P)
      call set_parameter(self%symbols, trim(self%names(q)), p(q))
   enddo
   call e%compile(self%text, ios, msg, variable=self%vars, degrees=self%degrees, symbols=self%symbols)
   if (ios /= 0_I4P) return
   do q = 1_I4P, size(self%x, kind=I4P)
      h = max(0.001_R8P * abs(self%x(q)), 8.0e-8_R8P * (abs(self%x(q)) + 1.0e-8_R8P))
      dfdx(q) = (e%value_at(self%x(q) + h, real_part=.true., host=self%host) - f(q)) / h
   enddo
   ok = all(ieee_is_finite(dfdx))
   endsubroutine script_model_slopes


   recursive subroutine call_command(self, tokens, is_call, iostat, iomsg)
   !< gnuplot `load FILE` and `call FILE [ARG1 ... ARG9]`: run the script FILE (a string expression), ARG0 its name
   !< and, for `call`, ARGC the number of arguments and ARG1 to ARG9 their texts (a quoted string as it is, a number
   !< as written, a variable or a parenthesized expression its value: a string as it is, an integer as it is, a real
   !< as `%g`; any other word as it is, gnuplot's `call "f" sub1`), ARGV their values (numbers for the numbers, as
   !< gnuplot's prepare_call); those variables are restored after it. The script is watched as a data file is.
   class(script_state),          intent(inout) :: self      !< Interpreter.
   type(token_object),            intent(in)    :: tokens(:) !< Statement tokens, the command first.
   logical,                       intent(in)    :: is_call   !< `call`, else `load`.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   character(len=*), parameter                  :: DIGITS = '0123456789' !< Argument numbers.
   character(len=*), parameter                  :: NAME_CHARS = &
                                                   UNAME_CHARS !< Names.
   type(saved_variable)                         :: saved(11) !< ARG0 to ARG9 and ARGC before the call.
   type(saved_array)                            :: saved_argv !< ARGV before the call.
   type(token_object), allocatable              :: args(:)   !< Argument texts.
   type(token_object)                           :: arg       !< One argument.
   type(value_object), allocatable              :: values(:) !< Argument values (ARGV).
   type(value_object)                           :: typed     !< One argument value.
   character(len=:), allocatable                :: file      !< Script.
   character(len=:), allocatable                :: command   !< `load` or `call`.
   character(len=:), allocatable                :: value     !< Value of an argument.
   character(len=:), allocatable                :: message   !< Error of the script.
   integer(I4P)                                 :: i         !< Token counter.
   integer(I4P)                                 :: k         !< Argument counter.
   integer(I4P)                                 :: status    !< Status of the script.
   logical                                      :: is_string !< A string value.
   real(R8P)                                    :: number    !< A numeric argument.

   iostat = 0_I4P
   iomsg = ''
   command = merge('call', 'load', is_call)
   if (size(tokens) < 2) then
      call fail(command//': a script file is expected', iostat, iomsg)
      return
   endif
   i = 2_I4P
   if (.not. string_expression(self, tokens, i, file, iostat, iomsg)) then
      iomsg = command//': '//iomsg
      return
   endif
   allocate(args(0), values(0))
   do while (i < size(tokens, kind=I4P))
      i = i + 1_I4P
      if (.not. is_call) then
         call fail('load: unexpected "'//tokens(i)%text//'" (call passes arguments)', iostat, iomsg)
         return
      endif
      if (tokens(i)%kind == TOKEN_STRING) then
         arg%text = tokens(i)%text
         ! by components: nvfortran 26.9 miscompiles constructors of types with deferred-length components
         typed = value_object()
         typed%is_string = .true.
         typed%s = arg%text
      elseif (tokens(i)%kind /= TOKEN_WORD) then
         call fail('call: unexpected "'//tokens(i)%text//'"', iostat, iomsg)
         return
      elseif (to_number(tokens(i)%text, number)) then
         ! a number as written; its value in ARGV
         arg%text = tokens(i)%text
         typed = value_object()
         typed%r = number
      elseif (verify(tokens(i)%text, NAME_CHARS) == 0 .and. .not. self%symbols%defined(tokens(i)%text)) then
         ! a word that names no variable: the word itself, gnuplot's pre-version 5 wrapping
         arg%text = tokens(i)%text
         typed = value_object()
         typed%is_string = .true.
         typed%s = arg%text
      else
         call self%symbols%evaluate_constant(tokens(i)%text, typed, iostat, iomsg, &
                                             degrees=self%figure%panels(self%figure%current)%degrees, host=self)
         if (iostat /= 0_I4P) then
            iomsg = 'call: '//iomsg
            return
         endif
         if (typed%is_string) then
            arg%text = typed%s
         elseif (typed%is_int) then
            arg%text = int_str(typed%i)
         else
            arg%text = c_real('', 0_I4P, -1_I4P, 'g', typed%r)
         endif
      endif
      if (size(args) == 9) then
         call fail('call: at most 9 arguments', iostat, iomsg)
         return
      endif
      call push(args, arg)
      call push(values, typed)
   enddo
   do k = 0_I4P, 9_I4P
      call self%symbols%save_variable('ARG'//DIGITS(k + 1_I4P:k + 1_I4P), saved(k + 1_I4P))
   enddo
   call self%symbols%save_variable('ARGC', saved(11))
   call self%symbols%save_array('ARGV', saved_argv)
   call self%symbols%set_string('ARG0', file)
   if (is_call) then
      do k = 1_I4P, 9_I4P
         if (k <= size(args, kind=I4P)) then
            call self%symbols%set_string('ARG'//DIGITS(k + 1_I4P:k + 1_I4P), args(k)%text)
         else
            call self%symbols%set_string('ARG'//DIGITS(k + 1_I4P:k + 1_I4P), '')
         endif
      enddo
      call self%symbols%set_value('ARGC', real(size(args), R8P), is_int=.true.)
      block
         type(value_list) :: argv !< The argument values.

         allocate(argv%set(size(values)))
         argv%set = .true.
         call move_alloc(values, argv%items)
         call self%symbols%store_array('ARGV', argv, iostat, iomsg)
         if (iostat /= 0_I4P) return
      endblock
   endif
   call register_file(self, file)
   call self%run_file(file, status, message)
   ! the ARG variables back, also after an error
   do k = 1_I4P, 11_I4P
      call self%symbols%restore(saved(k))
   enddo
   call self%symbols%restore_array(saved_argv)
   iostat = status
   iomsg = message
   endsubroutine call_command


   subroutine test_palette(self, iostat, iomsg)
   !< gnuplot `test palette`, as its command.c: the datablock $PALETTE, 256 rows `z r g b ntsc` of the current palette
   !< (%0.4f), and a page of its red, green, blue and NTSC gray profiles over the palette's color box, drawn by
   !< gnuplot's own script of settings and plot; the settings and the last plot are back after it (gnuplot's save_set),
   !< $PALETTE kept.
   class(script_state),          intent(inout) :: self      !< Interpreter.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   character(len=1), parameter                  :: NL = new_line('a') !< New line.
   type(axes_object)                            :: kept      !< The panel before.
   class(script_state), allocatable             :: before    !< The interpreter's settings `reset` changes, before.
   character(len=:), allocatable                :: caption   !< The figure's caption, before.
   character(len=:), allocatable                :: rows      !< The datablock's lines.
   character(len=40)                            :: row       !< One line.
   real(R8P)                                    :: c(3)      !< A color, channels 0..1.
   real(R8P)                                    :: z         !< Gray level.
   integer(I4P)                                 :: k         !< Row.

   iostat = 0_I4P
   iomsg = ''
   associate(panel => self%figure%panels(self%figure%current))
      rows = ''
      do k = 0_I4P, 255_I4P
         z = real(k, R8P) / 255.0_R8P
         c = panel%palette%rgb1(z)
         write(row, '(4(F6.4,1X),F6.4)') z, c, 0.299_R8P * c(1) + 0.587_R8P * c(2) + 0.114_R8P * c(3)
         rows = rows//trim(row)//NL
      enddo
      kept = panel
   endassociate
   call self%symbols%set_string('$PALETTE', rows)
   allocate(before, mold=self)
   call keep_settings(before, self)
   caption = ''
   if (allocated(self%figure%caption)) caption = self%figure%caption
   ! gnuplot's script, its reset leaving the palette (enable_reset_palette = 0); the NaN function that shows the color
   ! box written as an empty data item
   call self%run_text('reset', iostat, iomsg)
   if (iostat == 0_I4P) then
      self%figure%panels(self%figure%current)%palette = kept%palette
      call self%run_text("unset border; set tics scale 0; set cbtics 0,0.1,1 mirror format '' scale 1"//NL// &
                         "set xrange [0:1]; set yrange [0:1]; set zrange [0:1]; set cbrange [0:1]"//NL// &
                         "set colorbox horizontal user origin 0.05,0.02 size 0.925,0.12"//NL// &
                         "set lmargin at screen 0.05; set rmargin at screen 0.975; set bmargin at screen 0.22"//NL// &
                         "set tmargin at screen 0.86; set grid; set xtics 0,0.1; set ytics 0,0.1"//NL// &
                         "set key top right at screen 0.975,0.975 horizontal title 'R,G,B profiles of the current "// &
                         "color palette'"//NL// &
                         "plot $PALETTE using 1:(NaN):(0) with lines lc palette notitle, $PALETTE using 1:2 title "// &
                         "'red' with lines lt 1 lc rgb 'red', '' using 1:3 title 'green' with lines lt 1 lc rgb 'green'"// &
                         ", '' using 1:4 title 'blue' with lines lt 1 lc rgb 'blue', '' using 1:5 title 'NTSC' with "// &
                         "lines lt 1 lc rgb 'black'", iostat, iomsg)
   endif
   self%figure%panels(self%figure%current) = kept
   call keep_settings(self, before)
   self%symbols%timefmt = self%timefmt
   call self%figure%set_caption(caption)
   if (iostat /= 0_I4P) iomsg = 'test palette: '//iomsg
   endsubroutine test_palette


   subroutine test_terminal(self, tokens, iostat, iomsg)
   !< gnuplot `test` and `test terminal`, as its term.c test_term: the terminal's test page in its own units (the svg
   !< terminal's character cell, 0.7 x 1.5 font sizes, ticks half a character high): the border, the terminal's name,
   !< the true and estimated text sizes, enhanced and UTF-8 texts, justified and rotated texts, the tick size, the
   !< linetypes with their points, arrows, line widths, dash types, the fill patterns and two filled hexagons; drawn by
   !< a script of labels, arrows and objects at screen positions, the settings and the last plot back after it.
   class(script_state),          intent(inout) :: self      !< Interpreter.
   type(token_object),            intent(in)    :: tokens(:) !< Statement tokens, `test` first.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   character(len=1), parameter                  :: NL = new_line('a') !< New line.
   real(R8P), parameter                         :: PI_T = acos(-1.0_R8P) !< pi.
   type(axes_object)                            :: kept      !< The panel before.
   class(script_state), allocatable             :: before    !< The interpreter's settings, before.
   character(len=:), allocatable                :: caption   !< The figure's caption, before.
   character(len=:), allocatable                :: code      !< The page's script.
   real(R8P)                                    :: w, h      !< Page [px].
   real(R8P)                                    :: hc, vc    !< Character width and height [px].
   real(R8P)                                    :: ht, vt    !< Tick sizes [px].
   real(R8P)                                    :: pw, keh   !< Point width, linetype row height [px].
   real(R8P)                                    :: x, y, xl, yl, cx, cy, r !< Positions [px, y up].
   integer(I4P)                                 :: i, j, n   !< Counters.

   iostat = 0_I4P
   iomsg = ''
   if (size(tokens) > 1) then
      if (.not. keyword(tokens(2)%text, 'terminal', 4_I4P)) then
         call fail('test: palette or terminal expected, found "'//tokens(2)%text//'"', iostat, iomsg)
         return
      endif
   endif
   w = self%figure%width
   h = self%figure%height
   hc = 0.7_R8P * self%figure%font_size
   vc = 1.5_R8P * self%figure%font_size
   ht = vc / 2.0_R8P
   vt = vc / 2.0_R8P
   pw = ht
   keh = max(vt * 1.25_R8P, vc)
   n = 0_I4P
   code = "unset border; unset tics; unset key; set xrange [0:1]; set yrange [0:1]"//NL// &
          "set lmargin at screen 0; set rmargin at screen 1; set bmargin at screen 0; set tmargin at screen 1"//NL
   ! the border, the terminal and version
   call obj('rect from '//at(0.0_R8P, 0.0_R8P)//' to '//at(w - 1.0_R8P, h - 1.0_R8P)//' fs empty border lc black')
   call label(self%term_name//'  terminal test', 2.0_R8P * hc, h - vc, 'left')
   call label('gnuplot version 6.0.0  ', 2.0_R8P * hc, h - 2.25_R8P * vc, 'left')
   ! the axis linetype, dotted
   call arrow(w / 2.0_R8P, 0.0_R8P, w / 2.0_R8P, h - 1.0_R8P, "nohead lc rgb '#a0a0a0' dt 3")
   call arrow(0.0_R8P, h / 2.0_R8P, w - 1.0_R8P, h / 2.0_R8P, "nohead lc rgb '#a0a0a0' dt 3")
   ! the true text size (a box filled to the text) and the estimated one
   code = code//"set style textbox 1 opaque fc rgb '#ccccee' noborder margins 0,0"//NL
   call label('12345678901234567890', w / 2.0_R8P, h / 2.0_R8P, 'center boxed bs 1')
   call label('true vs. estimated text dimensions', w / 2.0_R8P, h / 2.0_R8P + 1.5_R8P * vc, 'center')
   call obj('rect from '//at(w / 2.0_R8P - 10.0_R8P * hc, h / 2.0_R8P - vc / 2.0_R8P)//' to '// &
            at(w / 2.0_R8P + 10.0_R8P * hc, h / 2.0_R8P + vc / 2.0_R8P)//' fs empty border lc black')
   ! enhanced text, UTF-8 (centred, as the label before them)
   call label('Enhanced text:   {x@_{0}^{n+1}}', w * 0.5_R8P, h * 0.40_R8P, 'center')
   call label('&{Enhanced text:  }{/:Bold Bold}{/:Italic  Italic}', w * 0.5_R8P, h * 0.35_R8P, 'center')
   call label('utf8: '//achar(195)//achar(133)//achar(226)//achar(134)//achar(146)//achar(226)//achar(136)// &
              achar(158), w * 0.5_R8P, h * 0.30_R8P, 'center')
   ! justification
   call label('left justified', w / 2.0_R8P, h / 2.0_R8P + vc * 6.0_R8P, 'left')
   call label('centre+d text', w / 2.0_R8P, h / 2.0_R8P + vc * 5.0_R8P, 'center')
   call label('right justified', w / 2.0_R8P, h / 2.0_R8P + vc * 4.0_R8P, 'right')
   ! the tick size (ticscale 1)
   call arrow(w / 2.0_R8P + ht * 2.0_R8P, h - 1.0_R8P, w / 2.0_R8P + ht * 2.0_R8P, h - vt, 'nohead lc black')
   call arrow(w / 2.0_R8P, h - vt * 2.0_R8P, w / 2.0_R8P + ht, h - vt * 2.0_R8P, 'nohead lc black')
   call label('show ticscale', w / 2.0_R8P - hc, h - vc, 'right')
   ! the linetypes and their points
   x = w - hc * 7.0_R8P - pw
   y = h - keh
   i = -2_I4P
   do while (y > keh)
      ! linetype 0 gnuplot's dotted gray axis line, -1 black
      if (i == -1_I4P) then
         call label('0', x, y, "right tc rgb '#a0a0a0'")
         call arrow(x + hc, y, x + hc * 5.0_R8P, y, "nohead lc rgb '#a0a0a0' dt 3")
         call label('', x + hc * 6.0_R8P + pw / 2.0_R8P, y, "point pt 0 lc rgb '#a0a0a0'")
      else
         call label(trim(int_str(int(i + 1_I4P, I8P))), x, y, 'right tc lt '//trim(int_str(int(i + 1_I4P, I8P))))
         call arrow(x + hc, y, x + hc * 5.0_R8P, y, 'nohead lt '//trim(int_str(int(i + 1_I4P, I8P))))
         if (i >= 0_I4P) call label('', x + hc * 6.0_R8P + pw / 2.0_R8P, y, 'point lt '// &
                                    trim(int_str(int(i + 1_I4P, I8P)))//' pt '//trim(int_str(int(i + 1_I4P, I8P))))
      endif
      y = y - keh
      i = i + 1_I4P
   enddo
   ! arrows, along the rotated texts
   x = 2.0_R8P * vc
   y = h / 2.0_R8P
   xl = ht * 7.0_R8P
   yl = vt * 7.0_R8P
   call arrow(x, y - yl, x, y + yl, 'heads filled lt 2')
   call arrow(x, y, x + xl, y + yl, 'head empty lt 2')
   call arrow(x, y, x + xl, y - yl, 'head nofilled lt 2')
   call label('rotated ce+ntred text', vc, h / 2.0_R8P, 'center rotate by 90 tc lt 2')
   call label('  rotate by +45', vc * 3.0_R8P, h / 2.0_R8P, 'left rotate by 45 tc lt 2')
   call label('  rotate by -45', vc * 3.0_R8P, h / 2.0_R8P, 'left rotate by -45 tc lt 2')
   ! line widths
   xl = w / 10.0_R8P
   yl = h / 25.0_R8P
   x = w * 0.075_R8P
   y = yl
   do i = 1_I4P, 6_I4P
      call arrow(x, y, x + xl, y, 'nohead lc black lw '//trim(int_str(int(i, I8P))))
      call label('  lw '//trim(int_str(int(i, I8P))), x + xl, y, 'left')
      y = y + yl
   enddo
   call label('linewidth', x, y, 'left')
   ! dash types
   x = w * 0.3_R8P
   y = yl
   do i = 1_I4P, 5_I4P
      call arrow(x, y, x + xl, y, 'nohead lc black lw 1 dt '//trim(int_str(int(i, I8P))))
      call label('  dt '//trim(int_str(int(i, I8P))), x + xl, y, 'left')
      y = y + yl
   enddo
   call label('dashtype', x, y, 'left')
   ! the fill patterns
   x = w * 0.5_R8P
   y = 0.0_R8P
   xl = w / 40.0_R8P
   yl = h / 8.0_R8P
   call label('pattern fill', x + xl * 7.0_R8P, y + yl + vc * 1.5_R8P, 'center')
   do i = 0_I4P, 8_I4P
      call obj('rect from '//at(x, y)//' to '//at(x + xl, y + yl)//' fs pattern '//trim(int_str(int(i, I8P)))// &
               ' border lc black fc black')
      call label(trim(int_str(int(i, I8P))), x + xl / 2.0_R8P, y + yl + vc * 0.5_R8P, 'center')
      x = x + xl * 1.5_R8P
   enddo
   ! two filled hexagons, opaque and half transparent
   cx = 0.70_R8P * w
   cy = 0.83_R8P * h
   r = w / 20.0_R8P
   do j = 0_I4P, 1_I4P
      block
         character(len=:), allocatable :: poly !< The polygon's vertices.
         real(R8P) :: ix, iy !< Its centre.

         ix = cx + real(j, R8P) * r
         iy = cy - real(j, R8P) * r / 2.0_R8P
         poly = 'polygon from '//at(ix + r, iy)
         do i = 1_I4P, 6_I4P
            poly = poly//' to '//at(ix + r * cos(2.0_R8P * PI_T * real(i, R8P) / 6.0_R8P), &
                                    iy + r * sin(2.0_R8P * PI_T * real(i, R8P) / 6.0_R8P))
         enddo
         if (j == 0_I4P) then
            call obj(poly//' fs solid noborder fc lt 3')
         else
            call obj(poly//' fs transparent solid 0.5 noborder fc lt 4')
         endif
      endblock
   enddo
   call label('filled polygons', cx, cy + r + vc * 0.5_R8P, 'center')
   code = code//'plot NaN notitle'
   ! run on a fresh panel, the settings back after it
   kept = self%figure%panels(self%figure%current)
   allocate(before, mold=self)
   call keep_settings(before, self)
   caption = ''
   if (allocated(self%figure%caption)) caption = self%figure%caption
   call self%run_text('reset', iostat, iomsg)
   if (iostat == 0_I4P) call self%run_text(code, iostat, iomsg)
   self%figure%panels(self%figure%current) = kept
   call keep_settings(self, before)
   self%symbols%timefmt = self%timefmt
   call self%figure%set_caption(caption)
   if (iostat /= 0_I4P) iomsg = 'test terminal: '//iomsg
   contains
      function at(px, py) result(text)
      !< `screen X, Y` of the point (`px`, `py`) [px, y up].
      real(R8P), intent(in)         :: px   !< Abscissa [px].
      real(R8P), intent(in)         :: py   !< Ordinate [px].
      character(len=:), allocatable :: text !< Position.
      character(len=24)             :: a, b !< Fractions.

      write(a, '(F12.7)') px / w
      write(b, '(F12.7)') py / h
      text = 'screen '//trim(adjustl(a))//', screen '//trim(adjustl(b))
      endfunction at

      subroutine label(text, px, py, options)
      !< A label: its text (single quotes doubled), place and options.
      character(len=*), intent(in) :: text    !< Text.
      real(R8P),        intent(in) :: px, py  !< Place [px].
      character(len=*), intent(in) :: options !< Options.
      integer(I4P)                 :: q       !< Character.
      character(len=:), allocatable :: quoted !< Text in single quotes.

      quoted = ''
      do q = 1_I4P, len(text, kind=I4P)
         quoted = quoted//text(q:q)
         if (text(q:q) == "'") quoted = quoted//"'"
      enddo
      n = n + 1_I4P
      code = code//'set label '//trim(int_str(int(n, I8P)))//" '"//quoted//"' at "//at(px, py)//' '//options//NL
      endsubroutine label

      subroutine arrow(x1, y1, x2, y2, options)
      !< An arrow from (`x1`, `y1`) to (`x2`, `y2`) [px].
      real(R8P),        intent(in) :: x1, y1, x2, y2 !< Ends [px].
      character(len=*), intent(in) :: options        !< Options.

      code = code//'set arrow from '//at(x1, y1)//' to '//at(x2, y2)//' '//options//NL
      endsubroutine arrow

      subroutine obj(spec)
      !< An object.
      character(len=*), intent(in) :: spec !< Its definition.

      code = code//'set object '//spec//NL
      endsubroutine obj
   endsubroutine test_terminal


   subroutine keep_settings(to, from)
   !< The interpreter's settings `reset` changes (beyond the panel), and the last plot, copied from `from` to `to`.
   class(script_state), intent(inout) :: to   !< Copy.
   class(script_state), intent(in)   :: from !< Original.

   to%function_style = from%function_style
   to%autotitle = from%autotitle
   if (allocated(from%line_styles)) to%line_styles = from%line_styles
   to%separator = from%separator
   to%missing = from%missing
   to%comments = from%comments
   to%column_headers = from%column_headers
   to%datafile_markdown = from%datafile_markdown
   to%samples = from%samples
   to%isosamples = from%isosamples
   to%isosamples1 = from%isosamples1
   to%samples2 = from%samples2
   to%uv_range = from%uv_range
   to%rgbmax = from%rgbmax
   to%chi_fraction = from%chi_fraction
   to%polar_grid = from%polar_grid
   to%timefmt = from%timefmt
   to%time_data = from%time_data
   to%dummy = from%dummy
   to%dummies = from%dummies
   to%mapping = from%mapping
   to%parametric = from%parametric
   if (allocated(from%last_plot)) to%last_plot = from%last_plot
   to%last_splot = from%last_splot
   if (allocated(from%arrow_styles)) to%arrow_styles = from%arrow_styles
   to%rectangle_style = from%rectangle_style
   endsubroutine keep_settings








   subroutine show_watchpoints(self, iostat, iomsg)
   !< gnuplot 6.0's `show watchpoints`: for each item of the last plot with watchpoints, its title, then each
   !< watchpoint's target (%.4g) and hits, in its axes' tick formats, on the standard error.
   class(script_state),          intent(inout) :: self   !< Interpreter.
   integer(I4P),                  intent(out)   :: iostat !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg  !< Error message.
   character(len=1), parameter                  :: TAB = achar(9) !< Tab.
   type(value_object)                           :: typed  !< A formatted value.
   integer(I4P)                                 :: k, j   !< Counters.
   integer(I4P)                                 :: last   !< Series of the last title printed.
   character(len=:), allocatable                :: title  !< Its title.

   iostat = 0_I4P
   iomsg = ''
   if (.not. allocated(self%watches)) return
   last = 0_I4P
   do k = 1_I4P, size(self%watches, kind=I4P)
      associate(w => self%watches(k))
         if (w%series /= last) then
            title = '(none)'
            if (w%panel <= size(self%figure%panels, kind=I4P)) then
               if (allocated(self%figure%panels(w%panel)%series)) then
                  if (w%series <= size(self%figure%panels(w%panel)%series, kind=I4P)) then
                     if (allocated(self%figure%panels(w%panel)%series(w%series)%title)) then
                        if (len(self%figure%panels(w%panel)%series(w%series)%title) > 0) &
                           title = self%figure%panels(w%panel)%series(w%series)%title
                     endif
                  endif
               endif
            endif
            write(error_unit, '(A)') 'Plot title:'//TAB//title
            last = w%series
         endif
         call self%symbols%evaluate_constant('sprintf("%.4g", '//real_text(w%target)//')', typed, iostat, iomsg, host=self)
         if (iostat /= 0_I4P) return
         write(error_unit, '(A)') TAB//'Watch '//trim(int_str(int(w%number, I8P)))//' target '//'xyz'(w%axis:w%axis)// &
                                  ' = '//typed%s//' '//TAB//'('//trim(int_str(int(size(w%hits, 2), I8P)))//' hits)'
         do j = 1_I4P, size(w%hits, 2, kind=I4P)
            block
               type(value_object) :: xs !< x text.
               type(value_object) :: ys !< y text.
               character(len=:), allocatable :: both !< "x : y" expression.

               both = hit_text(self, w, j)
               call self%symbols%evaluate_constant(both(1:index(both, '." : ".') - 1), xs, iostat, iomsg, host=self)
               if (iostat /= 0_I4P) return
               call self%symbols%evaluate_constant(both(index(both, '." : ".') + 7:), ys, iostat, iomsg, host=self)
               if (iostat /= 0_I4P) return
               write(error_unit, '(A)') TAB//TAB//'hit '//trim(int_str(int(j, I8P)))//TAB//'x '//xs%s//'  y '//ys%s
            endblock
         enddo
      endassociate
   enddo
   ! the blank line that ends a gnuplot `show`
   write(error_unit, '(A)') ''
   endsubroutine show_watchpoints


   subroutine pause_command(self, tokens, iostat, iomsg)
   !< gnuplot `pause SECONDS ["message"]`: the message on the standard error, then a wait of SECONDS (0: none); -1 waits
   !< for a line on the standard input (its end does not wait). `pause mouse [EVENTS] ["message"]`: no mouse here, the
   !< message only, as gnuplot on a terminal without one. With a plot in a loop, `while (1) { plot ...; pause 5 }`, the
   !< output is rewritten every 5 s: gnuplot 6.0's live idiom.
   class(script_state),          intent(inout) :: self      !< Interpreter.
   type(token_object),            intent(in)    :: tokens(:) !< Tokens after `pause`.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   character(len=:), allocatable                :: message   !< Message, unallocated if none.
   character(len=256)                           :: line      !< Line read.
   real(R8P)                                    :: seconds   !< Time to wait.
   integer(I4P)                                 :: i         !< Token counter.
   integer(I4P)                                 :: last      !< Last token of the time.
   integer(I4P)                                 :: ios       !< Read status.
   logical                                      :: mouse     !< `pause mouse`.

   iostat = 0_I4P
   iomsg = ''
   if (size(tokens) == 0) then
      call fail('pause: a time in seconds, -1 or mouse is expected', iostat, iomsg)
      return
   endif
   mouse = keyword(tokens(1)%text, 'mouse', 2_I4P) .and. tokens(1)%kind == TOKEN_WORD
   i = 1_I4P
   seconds = 0.0_R8P
   if (mouse) then
      ! the events (key$press, button1, button2, button3, close, any, comma separated) wait for nothing here; as
      ! gnuplot with a mouse, MOUSE_KEY and MOUSE_BUTTON are -1 (no key, no button)
      i = 2_I4P
      do while (i <= size(tokens, kind=I4P))
         if (tokens(i)%kind == TOKEN_STRING) exit
         if (tokens(i)%kind == TOKEN_WORD) then
            if (.not. (is_word(tokens(i)%text, 'button1 button2 button3 close any') .or. &
                       keyword(tokens(i)%text, 'keypress', 3_I4P))) then
               call fail('pause mouse: unknown event "'//tokens(i)%text//'"', iostat, iomsg)
               return
            endif
         endif
         i = i + 1_I4P
      enddo
      call self%symbols%set_value('MOUSE_KEY', -1.0_R8P, is_int=.true.)
      call self%symbols%set_value('MOUSE_BUTTON', -1.0_R8P, is_int=.true.)
   else
      last = expression_end(tokens, 1_I4P)
      call self%symbols%constant(expression_source(tokens(1:last)), seconds, iostat, iomsg, &
                                 degrees=self%figure%panels(self%figure%current)%degrees, host=self)
      if (iostat /= 0_I4P) then
         iomsg = 'pause: '//iomsg
         return
      endif
      i = last + 1_I4P
   endif
   if (i <= size(tokens, kind=I4P)) then
      if (.not. string_expression(self, tokens, i, message, iostat, iomsg)) then
         iomsg = 'pause: '//iomsg
         return
      endif
      if (i < size(tokens, kind=I4P)) then
         call fail('pause: unexpected "'//tokens(i + 1_I4P)%text//'"', iostat, iomsg)
         return
      endif
   endif
   flush(output_unit)
   if (seconds < 0.0_R8P) then
      if (allocated(message)) write(error_unit, '(A)', advance='no') message
      flush(error_unit)
      read(input_unit, '(A)', iostat=ios) line
   else
      if (allocated(message)) write(error_unit, '(A)') message
      flush(error_unit)
      if (seconds > 0.0_R8P) call sleep_ms(nint(1000.0_R8P * min(seconds, 1.0e9_R8P), I8P))
   endif
   endsubroutine pause_command


   subroutine reset_command(self, tokens, iostat, iomsg)
   !< gnuplot `reset [session|errors|bind]`: the plot settings back to their defaults, as gnuplot 6.0 keeps the
   !< terminal, the output, `set fit`, `set print`, `set table`, the multiplot, the linetypes (`set colorsequence`) and,
   !< a quirk kept, `set style data`. `reset session` also forgets the user variables, functions and arrays (the
   !< script arguments kept) and restores the default linetypes; `reset errors` and `reset bind` do nothing here.
   class(script_state),          intent(inout) :: self      !< Interpreter.
   type(token_object),            intent(in)    :: tokens(:) !< Tokens after `reset`.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   character(len=*), parameter                  :: DIGITS = '0123456789' !< Argument numbers.
   type(axes_object)                            :: fresh     !< Default panel.
   type(axes_object)                            :: kept      !< The panel before.
   type(saved_variable)                         :: saved(11) !< ARG0 to ARG9 and ARGC.
   type(saved_array)                            :: argv      !< ARGV.
   integer(I4P)                                 :: k         !< Counter.

   iostat = 0_I4P
   iomsg = ''
   if (size(tokens) > 1) then
      call fail('reset: unexpected "'//tokens(2)%text//'"', iostat, iomsg)
      return
   endif
   if (size(tokens) == 1) then
      if (is_word(tokens(1)%text, 'errors bind')) return
      if (tokens(1)%text /= 'session') then
         call fail('reset: session, errors or bind expected, found "'//tokens(1)%text//'"', iostat, iomsg)
         return
      endif
      do k = 0_I4P, 9_I4P
         call self%symbols%save_variable('ARG'//DIGITS(k + 1_I4P:k + 1_I4P), saved(k + 1_I4P))
      enddo
      call self%symbols%save_variable('ARGC', saved(11))
      call self%symbols%save_array('ARGV', argv)
      ! the datablocks are variables too: kept, as gnuplot's
      call clear_keeping_datablocks
      do k = 1_I4P, 11_I4P
         call self%symbols%restore(saved(k))
      enddo
      call self%symbols%restore_array(argv)
      ! gnuplot's own variables stay
      call gnuplot_values(self)
      ! program settings `reset` leaves, as gnuplot's session start
      self%overflow_mode = OVERFLOW_FLOAT
      self%minus_sign = .false.
      self%micro = .false.
   endif
   ! the current panel: its plot and linetypes kept, its place in a multiplot (the layout's); outside one `set size`
   ! and `set origin` back to 1,1 and 0,0, as gnuplot's reset
   kept = self%figure%panels(self%figure%current)
   self%figure%panels(self%figure%current) = fresh
   call self%figure%panels(self%figure%current)%set_defaults
   if (allocated(kept%series)) self%figure%panels(self%figure%current)%series = kept%series
   if (self%multiplot) then
      self%figure%panels(self%figure%current)%origin = kept%origin
      self%figure%panels(self%figure%current)%size = kept%size
   endif
   ! gnuplot's linetypes (and `set colorsequence`) survive `reset`, not `reset session`
   if (size(tokens) == 0) then
      if (allocated(kept%linecolors)) self%figure%panels(self%figure%current)%linecolors = kept%linecolors
      self%figure%panels(self%figure%current)%lt_lw = kept%lt_lw
      self%figure%panels(self%figure%current)%lt_dt = kept%lt_dt
      self%figure%panels(self%figure%current)%lt_pt = kept%lt_pt
      self%figure%panels(self%figure%current)%lt_ps = kept%lt_ps
   endif
   self%function_style = 'lines'
   self%autotitle = 'file'
   self%watch_labels = .false.
   self%watch_label_options = ''
   ! foresight's caption, a plot setting
   call self%figure%set_caption('')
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
   self%timefmt = '%d/%m/%y,%H:%M'
   self%symbols%timefmt = self%timefmt
   self%time_data = .false.
   self%dummy = ''
   self%dummies = ''
   self%mapping = 0_I4P
   self%parametric = .false.
   call default_styles(self)
   contains
      subroutine clear_keeping_datablocks
      !< Forget every symbol but the datablocks.
      type(symbols_object) :: blocks !< The datablocks.
      character(len=:), allocatable :: names(:) !< Datablock names.
      character(len=:), allocatable :: text     !< Datablock lines.
      logical                       :: found    !< Found.
      integer(I4P)                  :: j        !< Counter.

      call self%symbols%datablock_names(names)
      do j = 1_I4P, size(names, kind=I4P)
         call self%symbols%string_of(trim(names(j)), text, found)
         call blocks%set_string(trim(names(j)), text)
      enddo
      blocks%timefmt = self%symbols%timefmt
      self%symbols = blocks
      endsubroutine clear_keeping_datablocks
   endsubroutine reset_command




   subroutine array_command(symbols, text, degrees, iostat, iomsg, host)
   !< gnuplot `array NAME[N]`, `array NAME[N] = [E1, E2, ...]`, `array NAME = [E1, ...]`: `text` follows `array`.
   type(symbols_object),          intent(inout) :: symbols  !< Symbols.
   class(expression_host), intent(inout), optional :: host !< Interpreter running the expressions (function blocks).
   character(len=*),              intent(in)    :: text     !< Text after `array`.
   logical,                       intent(in)    :: degrees  !< Angles in degrees.
   integer(I4P),                  intent(out)   :: iostat   !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg    !< Error message.
   character(len=*), parameter   :: LETTERS = UNAME_START
   character(len=:), allocatable :: s        !< Text, blanks around removed.
   character(len=:), allocatable :: name     !< Array name.
   character(len=:), allocatable :: size_text !< Size expression.
   character(len=:), allocatable :: list     !< Element list.
   type(token_object), allocatable :: parts(:) !< Element expressions.
   character(len=:), allocatable :: items(:) !< Element expressions, one array.
   integer(I4P)                  :: e        !< Name end.
   integer(I4P)                  :: close    !< Closing bracket.
   integer(I4P)                  :: width    !< Longest element expression.
   integer(I4P)                  :: k        !< Counter.

   iostat = 0_I4P
   iomsg = ''
   s = trim(adjustl(text))
   e = 0_I4P
   if (len(s) > 0) then
      if (scan(s(1:1), LETTERS) > 0) e = verify(s, UNAME_CHARS, kind=I4P)
   endif
   if (len(s) == 0 .or. e == 1_I4P .or. (e == 0_I4P .and. scan(s(1:1), LETTERS) == 0)) then
      call fail('array: a name is expected, array NAME[N] or array NAME = [...]', iostat, iomsg)
      return
   endif
   if (e == 0_I4P) e = len(s, kind=I4P) + 1_I4P
   name = s(1:e - 1_I4P)
   s = trim(adjustl(s(e:)))
   size_text = ''
   if (len(s) > 0) then
      if (s(1:1) == '[') then
         close = closing_bracket(s, 1_I4P)
         if (close == 0_I4P) then
            call fail('array '//name//': "]" expected', iostat, iomsg)
            return
         endif
         size_text = s(2:close - 1_I4P)
         if (len_trim(size_text) == 0) then
            call fail('array '//name//': a size is expected in [N]', iostat, iomsg)
            return
         endif
         s = trim(adjustl(s(close + 1_I4P:)))
      endif
   endif
   if (len(s) == 0) then
      if (len(size_text) == 0) then
         call fail('array '//name//': a size [N] or the elements = [...] are expected', iostat, iomsg)
         return
      endif
      call symbols%declare_array(name, size_text, iostat=iostat, iomsg=iomsg, degrees=degrees, host=host)
      return
   endif
   if (s(1:1) /= '=') then
      call fail('array '//name//': "=" expected, found "'//s//'"', iostat, iomsg)
      return
   endif
   s = trim(adjustl(s(2:)))
   close = 0_I4P
   if (len(s) > 0) then
      if (s(1:1) == '[') close = closing_bracket(s, 1_I4P)
   endif
   if (close /= len(s, kind=I4P)) then
      ! another array or a slice of one, array C = A[2:3]
      block
         type(value_list) :: elements !< Its elements.
         logical          :: found    !< An array or a slice.

         call symbols%array_value(s, elements, found, iostat, iomsg, degrees, host=host)
         if (iostat /= 0_I4P) return
         if (found .and. len(size_text) == 0) then
            call symbols%store_array(name, elements, iostat, iomsg)
            return
         endif
      endblock
      call fail('array '//name//': the elements in brackets are expected, = [E1, E2, ...]', iostat, iomsg)
      return
   endif
   list = s(2:close - 1_I4P)
   call split_arguments(list, parts)
   width = 1_I4P
   do k = 1_I4P, size(parts, kind=I4P)
      if (len_trim(parts(k)%text) == 0) then
         call fail('array '//name//': an empty element in "['//list//']"', iostat, iomsg)
         return
      endif
      width = max(width, len(parts(k)%text, kind=I4P))
   enddo
   allocate(character(len=width) :: items(size(parts)))
   do k = 1_I4P, size(parts, kind=I4P)
      items(k) = parts(k)%text
   enddo
   call symbols%declare_array(name, size_text, items, iostat, iomsg, degrees, host=host)
   endsubroutine array_command


   recursive subroutine exit_command(self, statement, command, iostat, iomsg)
   !< gnuplot `exit`, `exit message "text"` (the text on the standard error), `exit error "text"`, `exit status N`,
   !< `exit gnuplot`, `quit`: `exit` ends the script file being read, as `return` (signal 3); the others the run
   !< (signal 4), `exit status N` with N its status.
   class(script_state),          intent(inout) :: self      !< Interpreter.
   character(len=*),              intent(in)    :: statement !< The statement.
   character(len=*),              intent(in)    :: command   !< `exit` or `quit`.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   character(len=:), allocatable                :: rest      !< Text after the command.
   character(len=:), allocatable                :: word      !< Option.
   character(len=:), allocatable                :: text      !< Message.
   logical                                      :: is_string !< A string value.
   real(R8P)                                    :: v         !< Status.

   iostat = 0_I4P
   iomsg = ''
   rest = trim(adjustl(statement))
   rest = trim(adjustl(rest(len(command) + 1:)))
   if (command == 'quit') then
      if (len(rest) > 0) then
         call fail('quit takes nothing after it', iostat, iomsg)
         return
      endif
      self%loop_signal = 4_I4P
      return
   endif
   word = leading_word(rest)
   if (len(word) > 0) rest = trim(adjustl(rest(len(word) + 1:)))
   select case (word)
   case ('')
      if (len(rest) > 0) then
         call fail('exit: message, error, status or gnuplot expected, found "'//rest//'"', iostat, iomsg)
         return
      endif
      self%loop_signal = 3_I4P
   case ('message', 'error')
      call self%symbols%text_of(rest, text, is_string, iostat, iomsg, host=self)
      if (iostat /= 0_I4P) then
         iomsg = 'exit '//word//': '//iomsg
         return
      endif
      if (word == 'error') then
         call fail(text, iostat, iomsg)
         return
      endif
      write(error_unit, '(A)') text
      self%loop_signal = 3_I4P
   case ('status')
      call self%symbols%constant(rest, v, iostat, iomsg, host=self)
      if (iostat /= 0_I4P) then
         iomsg = 'exit status: '//iomsg
         return
      endif
      self%exit_status = int(v, I4P)
      self%loop_signal = 4_I4P
   case ('gnuplot')
      self%loop_signal = 4_I4P
   case default
      call fail('exit: message, error, status or gnuplot expected, found "'//word//'"', iostat, iomsg)
   endselect
   endsubroutine exit_command

endmodule foresight_script_commands
