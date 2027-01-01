!< foresight_script_state, interpreter state type, helper types, constants and core primitives.
module foresight_script_state
!< foresight_script_state, interpreter state type, helper types, constants and core primitives.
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


implicit none
private
public :: script_state
public :: line_style_object
public :: polar_grid_type
public :: loop_level
public :: local_state
public :: watch_object
public :: push
public :: DUMB_CELL
public :: MESH_DATA
public :: FOREVER
public :: LC_VARIABLE
public :: LC_RGB_VARIABLE
public :: LC_PALETTE_Z
public :: PI_SCRIPT
public :: LC_PALETTE_CB
public :: LC_PALETTE_FRAC
public :: FUNCTION_STYLES
public :: WATCH_TAG
public :: push_line_style
public :: fail
public :: keyword
public :: is_word

interface push
   module procedure push_line_style
endinterface push

real(R8P), parameter :: DUMB_CELL(2) = [0.55_R8P, 1.25_R8P] !< Text device cell size [font size].
character(len=*),  parameter :: MESH_DATA = '$__mesh' !< Name of the data of a `mesh` item, before its number.
integer(I4P),      parameter :: FOREVER = 1000_I4P !< Values of an unbounded plot iteration, `for [i=A:*]`, at most.
character(len=12), parameter :: LC_VARIABLE     = '*variable'    !< `lc variable` marker in a line color.
character(len=12), parameter :: LC_RGB_VARIABLE = '*rgbvariable' !< `lc rgb variable` marker in a line color.
character(len=12), parameter :: LC_PALETTE_Z    = '*palettez'    !< `lc palette [z]` marker in a line color.
real(R8P),         parameter :: PI_SCRIPT       = 4.0_R8P * atan(1.0_R8P) !< pi.
character(len=12), parameter :: LC_PALETTE_CB   = '*palettecb'   !< `lc palette cb V` marker in a line color.
character(len=12), parameter :: LC_PALETTE_FRAC = '*palettefrac' !< `lc palette frac F` marker in a line color.
character(len=*), parameter :: FUNCTION_STYLES = 'lines, points, linespoints, impulses, steps, fsteps, histeps, dots, '// &
                                                  'boxes, filledcurves or pm3d (splot)' !< Styles
                                                 !< drawing functions.

type :: line_style_object
   !< Line properties: a `set style line`, or the options of a plot item; unallocated means the default.
   integer(I4P)                  :: id = 0_I4P !< Style number.
   character(len=:), allocatable :: lc         !< Color.
   real(R8P),        allocatable :: lw         !< Line width.
   integer(I4P),     allocatable :: dt         !< Dash type.
   real(R8P),        allocatable :: ps         !< Point size.
   integer(I4P),     allocatable :: pt         !< Point type.
   integer(I4P),     allocatable :: pi         !< A point every N (`pointinterval`).
   real(R8P)                     :: palette = 0.0_R8P !< Value of `lc palette cb V` or `frac F`.
   character(len=:), allocatable :: pt_char    !< A character as the point (`pt "c"`).
   integer(I4P),     allocatable :: pn         !< About N points evenly spread (`pointnumber`).
   character(len=:), allocatable :: colormap   !< A named colormap (`lc palette NAME`).
   integer(I4P)                  :: ptdef = 0_I4P !< Default point type from `lt N`/`ls N` (gnuplot), 0 if none.
endtype line_style_object

type :: polar_grid_type
   !< gnuplot's `set polar grid`: the polar grid of `with surface` and the weighting of the data on it.
   integer(I4P) :: theta_segments = 24_I4P      !< Angular segments.
   integer(I4P) :: r_segments = 10_I4P          !< Radial segments.
   integer(I4P) :: mode = 1_I4P                 !< Weighting: 1 qnorm, 2 gauss, 3 cauchy, 4 exp, 5 box.
   integer(I4P) :: norm_q = 1_I4P               !< qnorm power.
   logical      :: kdensity = .false.           !< Sums of weights (a kernel density), not weighted means.
   real(R8P)    :: scale = 1.0_R8P              !< Distance scale of the kernels.
   real(R8P)    :: rmin = 0.0_R8P               !< Radial clipping start (`r [min:max]`).
   real(R8P)    :: rmax = huge(1.0_R8P)         !< Radial clipping end.
   real(R8P)    :: tmin = 0.0_R8P               !< Angular clipping start [deg] (`theta [min:max]`).
   real(R8P)    :: tmax = 360.0_R8P             !< Angular clipping end [deg].
endtype polar_grid_type

type :: loop_level
   !< One `for [...]` clause of a plot item: its variable, values, the value in use and the variable before the loop.
   character(len=:), allocatable   :: name           !< Loop variable.
   type(token_object), allocatable :: values(:)      !< Values, as text.
   logical                         :: words = .false. !< String values.
   integer(I4P)                    :: pos = 1_I4P    !< Value in use.
   type(saved_variable)            :: saved          !< The variable before the loop.
   logical                         :: forever = .false. !< `for [i=A:*]`: until an item yields no valid point.
   character(len=:), allocatable   :: clause         !< The clause, evaluated again when an outer variable moves.
   logical                         :: dependent = .false. !< Bounds depending on an outer variable.
endtype loop_level

type :: local_state
   !< A variable made `local` in a function block: its state before, restored when the block ends.
   type(saved_variable) :: v !< The variable of the name.
   type(saved_array)    :: a !< The array of the name.
endtype local_state

integer(I4P), parameter :: WATCH_TAG = 1000000000_I4P !< Tags of the watchpoint hit labels: WATCH_TAG + k.

type :: watch_object
   !< A watchpoint of a plot item (gnuplot 6.0's watch.c): the target of the curve it watches, its hits.
   integer(I4P)           :: panel  = 1_I4P   !< Panel of the curve.
   integer(I4P)           :: series = 0_I4P   !< The curve, its series in the panel.
   integer(I4P)           :: axis   = 0_I4P   !< Target: 1 x, 2 y, 3 z.
   real(R8P)              :: target = 0.0_R8P !< Target value.
   integer(I4P)           :: number = 0_I4P   !< N of its array WATCH_N, counted over the plot's items.
   real(R8P), allocatable :: hits(:,:)        !< Hits (2, hit): x and y.
endtype watch_object

type, abstract, extends(expression_host) :: script_state
   !< Script interpreter state; the host of the expressions it runs (function blocks, assigned variables, voxels).
   real(R8P)                       :: palette_cb(2) = [0.0_R8P, 1.0_R8P] !< Color axis range of `palette(z)` (the
                                                               !< current panel's, set before each statement).
   logical                         :: palette_log = .false.    !< That color axis is a log one.
   character(len=1024)             :: warned_families = ''     !< Font families warned about (not compiled in),
                                                               !< `|name|` each.
   type(figure_object)             :: figure                   !< Figure being built.
   character(len=:), allocatable   :: output                   !< Current output file.
   logical                         :: output_set = .false.     !< Output set by `set output`.
   logical                         :: drew = .false.           !< A page was written (a plot, a test page).
   character(len=:), allocatable   :: default_output           !< The output given at init, back after a bare
                                                               !< `set output`.
   character(len=:), allocatable   :: previous_file            !< File of the last plot item, for `''`.
   character(len=:), allocatable   :: last_plot                !< Items of the last plot, for `replot`.
   type(token_object), allocatable :: data_files(:)            !< Data files read, for watching.
   integer(I4P)                    :: live_refresh = 0_I4P     !< HTML reload period applied when none is set [s].
   logical                         :: multiplot = .false.      !< Inside `set multiplot`.
   logical                         :: layout_kept = .false.    !< An origin and size set before a multiplot layout.
   real(R8P)                       :: kept_origin(2) = 0.0_R8P !< That origin, back after `unset multiplot`.
   real(R8P)                       :: kept_size(2) = 1.0_R8P   !< That size, back after `unset multiplot`.
   logical                         :: parametric = .false.     !< gnuplot `set parametric`: function items in pairs,
                                                                !< x(t), y(t) over trange.
   logical                         :: advance_pending = .false. !< A multiplot panel was plotted: the next command
                                                                !< opens the next panel.
   character(len=:), allocatable   :: data_style               !< Default plot style, `set style data`.
   character(len=:), allocatable   :: function_style           !< Default function style, `set style function`.
   character(len=:), allocatable   :: autotitle                !< Untitled items: `file` (as written), `columnhead`,
                                                                !< `none` (gnuplot `set key [no]autotitle`).
   type(line_style_object), allocatable :: line_styles(:)      !< `set style line` definitions.
   type(polar_grid_type)           :: polar_grid               !< `set polar grid`.
   character(len=:), allocatable   :: separator                !< Data cell separators, empty for whitespace.
   character(len=:), allocatable   :: missing                  !< Missing data string, empty for none.
   character(len=:), allocatable   :: comments                 !< Characters starting a comment in data files.
   logical                         :: textbox_drawn(0:3) = .true. !< `set style textbox [N]`: the boxed texts of style N
                                                               !< have their box (opaque, or a border: gnuplot's svg
                                                               !< draws the background then).
   logical                         :: datafile_markdown = .false. !< `set datafile markdown` (foresight): files and
                                                                   !< datablocks read as Markdown tables.
   logical                         :: column_headers = .false. !< `set datafile columnheaders`: the first row of each
                                                               !< dataset is a header.
   integer(I4P)                    :: samples = 100_I4P        !< Function samples, `set samples`.
   real(R8P)                       :: rgbmax = 255.0_R8P       !< Full intensity of RGB image components, `set rgbmax`.
   integer(I4P)                    :: binary_count = 0_I4P     !< Datablocks made of binary files (`$__binaryN`).
   type(token_object), allocatable :: mesh_runs(:)             !< Runs whose newest checkpoint is shown (`mesh step
                                                               !< last`): watched for a new one.
   integer(I8P), allocatable       :: mesh_steps(:)            !< The iteration of each shown, -1 if none is complete yet.
   logical                         :: mesh_warned = .false.    !< A derivative without ghosts was told.
   type(mesh_item), allocatable    :: mesh_sources(:)          !< The `mesh` items of the command running: their rows are
                                                               !< the data `$__meshN`.
   type(vgrid_object), allocatable :: vgrids(:)                !< Voxel grids (`set vgrid $name`).
   integer(I4P)                    :: vgrid_active = 0_I4P     !< The active one, 0 for none.
   logical                         :: iso_triangles = .false.  !< `set isosurface triangles` (else mixed).
   integer(I4P)                    :: iso_inside = 1_I4P       !< `set isosurface insidecolor N` (read, unused).
   real(R8P)                       :: chi_fraction = 0.6_R8P   !< Default concave hull length, a fraction of the longest
                                                               !< convex hull edge (`set chi_shape fraction`).
   type(symbols_object)            :: symbols                  !< User variables and functions, `a = 2`, `f(x) = ...`.
   type(fit_settings)              :: fit_options              !< `set fit` limit, maxiter, lambda, scaling options.
   character(len=7)                :: fit_verbosity = 'quiet'  !< `set fit quiet|results|brief`: the report on the
                                                               !< standard error (none by default, unlike gnuplot).
   character(len=:), allocatable   :: fit_logfile              !< `set fit logfile`, empty for none (the default).
   logical                         :: fit_errorvariables = .true. !< `set fit errorvariables`: NAME_err set.
   logical                         :: fit_covariancevariables = .false. !< `set fit covariancevariables`:
                                                                        !< FIT_COV_A_B set.
   character(len=:), allocatable   :: timefmt                  !< Input time format, gnuplot `set timefmt`.
   logical                         :: time_data(4) = .false.   !< Time data on x, y, y2, x2 (`set xdata time`).
   character(len=:), allocatable   :: print_file               !< `set print`: '' the standard error (gnuplot's
                                                               !< default), '-' the standard output, else a file.
   integer(I4P)                    :: loop_depth = 0_I4P       !< Loops (`do for`, `while`) being run.
   integer(I4P)                    :: loop_signal = 0_I4P      !< `break` (1) or `continue` (2) pending, else 0.
   logical                         :: table = .false.          !< `set table`: plots write their points as text.
   type(arrow_object), allocatable :: arrow_styles(:)          !< `set style arrow N` definitions (their tags).
   type(shape_object)              :: rectangle_style          !< `set style rectangle`: new rectangles' style.
   character(len=:), allocatable   :: table_file               !< Target — a file, a datablock (`$NAME`), '-' the
                                                               !< standard output.
   character(len=1)                :: table_sep = achar(9)     !< `set table separator`, of `plot with table`.
   logical                         :: table_markdown = .false. !< `set table ... markdown` (foresight): Markdown pipe
                                                               !< tables.
   integer(I4P)                    :: block_depth = 0_I4P      !< Function blocks running.
   logical                         :: returned = .false.       !< `return EXPR` gave the running block a value.
   type(value_object)              :: return_value             !< That value.
   type(local_state), allocatable  :: locals(:)                !< Variables made `local` by the running blocks.
   character(len=:), allocatable   :: encoding                 !< `set encoding`: GPVAL_ENCODING, `default` or `utf8`.
   logical                         :: minus_sign = .false.     !< `set minussign`: no effect with the default encoding.
   logical                         :: micro = .false.          !< `set micro`: no effect with the default encoding.
   character(len=:), allocatable   :: term_name                !< The terminal: GPVAL_TERM.
   real(R8P)                       :: element_scale = 1.0_R8P  !< px of a text element's font size (`set title font
                                                               !< ",18"`): 1 (svg), its points times fontscale drawn at
                                                               !< 4/3 (gnuplot's cairo terminals).
   integer(I4P), public            :: exit_status = 0_I4P      !< `exit status N`: the status the run ends with.
   character(len=:), allocatable   :: dummy                    !< `set dummy NAME`: the functions' variable, empty for
                                                               !< gnuplot's (x, t in polar mode).
   integer(I4P)                    :: isosamples = 10_I4P      !< `set isosamples N,M`: M, the v samples of `'++'`
                                                               !< and the iso-curves of y of the splot functions.
   integer(I4P)                    :: isosamples1 = 10_I4P     !< N: the iso-curves of x of the splot functions.
   integer(I4P)                    :: samples2 = 100_I4P       !< `set samples N,M`: M, the samples along y of the
                                                               !< splot functions' iso-curves of x.
   logical                         :: last_splot = .false.     !< The last plot a splot (for replot, refresh).
   real(R8P)                       :: uv_range(2, 2) = reshape([-5.0_R8P, 5.0_R8P, -5.0_R8P, 5.0_R8P], [2, 2])
                                                               !< `set urange`, `set vrange` (columns u, v).
   character(len=:), allocatable   :: data_curve               !< `set style data filledcurves OPTIONS`: the options
                                                               !< of the data filledcurves given none.
   character(len=:), allocatable   :: function_curve           !< The same of the functions (`set style function`).
   character(len=64), allocatable  :: colormap_names(:)        !< Named colormaps (`set colormap new NAME`).
   integer(I4P)                    :: mapping = 0_I4P          !< `set mapping`: 0 cartesian, 1 spherical (theta,
                                                               !< phi, r), 2 cylindrical (theta, z, r) splot data.
   character(len=:), allocatable   :: dummies                  !< `set dummy` names, blank separated (the variables of
                                                               !< a fit of several), empty for gnuplot's x y.
   type(colormap_object), allocatable :: colormaps(:)          !< Their palettes and ranges.
   type(watch_object), allocatable :: watches(:)               !< Watchpoints of the last plot's items (`watch y=V`).
   logical                         :: watch_labels = .false.   !< `set style watchpoint labels`: the hits labelled.
   character(len=:), allocatable   :: watch_label_options      !< The label options of `set style watchpoint labels`.
   contains
      procedure(script_execute_iface),    pass(self), deferred :: execute
      procedure(script_run_file_iface),   pass(self), deferred :: run_file
      procedure(script_run_text_iface),   pass(self), deferred :: run_text
      procedure(script_assignment_iface), pass(self), deferred :: assignment
      procedure(script_plot_iface),       pass(self), deferred :: plot_command
      procedure(script_tokens_iface),     pass(self), deferred :: set_command
      procedure(script_tokens_iface),     pass(self), deferred :: unset_command
endtype script_state

abstract interface
   recursive subroutine script_execute_iface(self, statement, iostat, iomsg)
   !< Execute one statement.
   import :: I4P, script_state
   class(script_state),           intent(inout), target :: self      !< Interpreter.
   character(len=*),              intent(in)            :: statement !< Statement.
   integer(I4P),                  intent(out)           :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)           :: iomsg     !< Error message.
   endsubroutine script_execute_iface

   recursive subroutine script_run_file_iface(self, file, iostat, iomsg, args)
   !< Run a script file.
   import :: I4P, script_state
   class(script_state),           intent(inout)        :: self    !< Interpreter.
   character(len=*),              intent(in)           :: file    !< Script file.
   integer(I4P),                  intent(out)          :: iostat  !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg   !< Error message.
   character(len=*),              intent(in), optional :: args(:) !< Script arguments.
   endsubroutine script_run_file_iface

   recursive subroutine script_run_text_iface(self, text, iostat, iomsg, source)
   !< Run script text.
   import :: I4P, script_state
   class(script_state),           intent(inout), target :: self   !< Interpreter.
   character(len=*),              intent(in)            :: text   !< Script text.
   integer(I4P),                  intent(out)           :: iostat !< 0 on success.
   character(len=:), allocatable, intent(out)           :: iomsg  !< Error message.
   character(len=*),              intent(in), optional  :: source !< Source name.
   endsubroutine script_run_text_iface

   recursive function script_assignment_iface(self, statement, iostat, iomsg) result(done)
   !< Variable assignment or function definition.
   import :: I4P, script_state
   class(script_state),           intent(inout) :: self      !< Interpreter.
   character(len=*),              intent(in)    :: statement !< Statement.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   logical                                      :: done      !< Handled.
   endfunction script_assignment_iface

   recursive subroutine script_plot_iface(self, tokens, text, iostat, iomsg, three_d)
   !< `plot` or `splot` command.
   import :: I4P, script_state, token_object
   class(script_state),           intent(inout) :: self      !< Interpreter.
   type(token_object),            intent(in)    :: tokens(:) !< Tokens.
   character(len=*),              intent(in)    :: text      !< Source text.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   logical,             optional, intent(in)    :: three_d   !< A splot.
   endsubroutine script_plot_iface

   recursive subroutine script_tokens_iface(self, tokens, iostat, iomsg)
   !< Token-list command (`set` / `unset`).
   import :: I4P, script_state, token_object
   class(script_state),           intent(inout) :: self      !< Interpreter.
   type(token_object),            intent(in)    :: tokens(:) !< Option tokens.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   endsubroutine script_tokens_iface
endinterface

contains
   pure subroutine push_line_style(list, item)
   !< Append `item` to `list` (an unallocated `list` is empty), through a temporary: see `push`.
   type(line_style_object), allocatable, intent(inout) :: list(:)  !< List.
   type(line_style_object),              intent(in)    :: item     !< New item.
   type(line_style_object), allocatable                :: grown(:) !< List, one more.
   integer(I4P)                                        :: n        !< Items before the push.

   n = 0_I4P
   if (allocated(list)) n = size(list, kind=I4P)
   allocate(grown(n + 1_I4P))
   if (n > 0_I4P) grown(1_I4P:n) = list
   grown(n + 1_I4P) = item
   call move_alloc(grown, list)
   endsubroutine push_line_style

   pure subroutine fail(message, iostat, iomsg)
   !< Set an error.
   character(len=*),              intent(in)  :: message !< Error message.
   integer(I4P),                  intent(out) :: iostat  !< Set to 1.
   character(len=:), allocatable, intent(out) :: iomsg   !< Set to `message`.

   iostat = 1_I4P
   iomsg = message
   endsubroutine fail


   pure function keyword(word, full, minimum) result(match)
   !< Whether `word` abbreviates `full` with at least `minimum` characters, as gnuplot keywords.
   character(len=*), intent(in) :: word    !< Word.
   character(len=*), intent(in) :: full    !< Full keyword.
   integer(I4P),     intent(in) :: minimum !< Shortest accepted abbreviation.
   logical                      :: match   !< Match.

   match = len(word) >= minimum .and. len(word) <= len(full)
   if (match) match = full(1:len(word)) == word
   endfunction keyword


   pure function is_word(word, words) result(found)
   !< Whether `word` is one of the blank separated `words`.
   character(len=*), intent(in) :: word  !< Word.
   character(len=*), intent(in) :: words !< Blank separated words.
   logical                      :: found !< Found.

   found = len(word) > 0 .and. index(' '//words//' ', ' '//word//' ') > 0
   endfunction is_word

endmodule foresight_script_state
