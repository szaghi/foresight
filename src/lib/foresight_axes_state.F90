!< foresight_axes_state, panel state type, helper types, constants and shared helpers.
module foresight_axes_state
!< foresight_axes_state, panel state type, helper types, constants and shared helpers.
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
use foresight_enhanced, only : has_markup, markup_literal, markup_plain
use foresight_math, only : has_math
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


implicit none
private
public :: axes_state
public :: panels_alt_text
public :: wall_polygon
public :: paxis_object
public :: boxplot_style
public :: colorbox_object
public :: colormap_object
public :: pm3d_queue
public :: boundary_object
public :: PAD
public :: TICK_MAJOR
public :: TICK_MINOR
public :: GAP
public :: LINE_HEIGHT
public :: HIST_CLUSTERED
public :: HIST_ROWSTACKED
public :: HIST_COLUMNSTACKED
public :: HIST_ERRORBARS
public :: SAMPLE_LENGTH
public :: MAX_LINETYPES
public :: CHAR_WIDTH
public :: CHAR_HEIGHT
public :: CAP_LENGTH
public :: FRAME_COLOR
public :: GRID_COLOR
public :: GRID_DASHES
public :: WINDOW_FILL
public :: DIGIT_HEIGHT
public :: COLORBOX_SIZE
public :: POLAR_STYLES
public :: CIRCLE_SIDES
public :: PI_R8
public :: tick_length
public :: out_shift
public :: data_extent
public :: axes_extent
public :: series_extent
public :: set_defaults
public :: rotated_anchor
public :: y_rotated_anchor
public :: rotated_span
public :: rotated_extent
public :: rotated_rise
public :: rotated_reach
public :: x2labels_rise
public :: x2_room
public :: stacked_column
public :: stack_names
public :: group_rows
public :: xlabels_extent
public :: mask_polygons
public :: series_palette
public :: in_set_range
public :: axis_markup
public :: place_words
public :: style_words
public :: family_word
public :: plain_word
public :: grid_words
public :: grid_dash_array
public :: page_angle
public :: key_gnuplot
public :: key_samplen
public :: key_sample_gnuplot
public :: key_entry_gnuplot
public :: key_sample
public :: key_place
public :: resample
public :: drop_last
public :: last_drawable
public :: outline
public :: image_range
public :: polar_extent
public :: polar_bands
public :: polar_positive_min
public :: polar_rho
public :: polar_window
public :: polar_project
public :: boxplot_words
public :: curve_words
public :: spider_words
public :: head_words
public :: label_words
public :: scan_word
public :: polar_series
public :: is_panel_chart
public :: has_image
public :: any_image
public :: paint_series
public :: notes_in_palette
public :: note_palette_colors
public :: effective_palette
public :: is_readout
public :: title_rows
public :: has_title
public :: gnuplot_tb_margins
public :: text_lines
public :: colorbox_width
public :: colorbox_height
public :: data_label_lines
public :: plain_ticks
public :: time_attribute
public :: one_line
public :: label_rows
public :: element_px
public :: row_step
public :: text_rows
public :: lines_text
public :: tick_label
public :: tex_tick
public :: draw_stamp
public :: on_zero
public :: limits
public :: offset_px
public :: in_range
public :: within
public :: label_dx
public :: label_dy
public :: axes_names
public :: readout_position
public :: key_position
public :: histep_edges_of
public :: box_edges_of

real(R8P),        parameter :: PAD           = 10.0_R8P  !< Outer padding [px].
real(R8P),        parameter :: TICK_MAJOR    = 6.0_R8P   !< Major tick length [px].
real(R8P),        parameter :: TICK_MINOR    = 3.0_R8P   !< Minor tick length [px].
real(R8P),        parameter :: GAP           = 6.0_R8P   !< Gap between border, tick labels and axis labels [px].
real(R8P),        parameter :: LINE_HEIGHT   = 1.25_R8P  !< Text line height [font size].
integer(I4P),     parameter :: HIST_CLUSTERED     = 0_I4P !< Histograms side by side in each row.
integer(I4P),     parameter :: HIST_ROWSTACKED    = 1_I4P !< Histograms stacked by row.
integer(I4P),     parameter :: HIST_COLUMNSTACKED = 2_I4P !< One stack per histogram, its rows stacked.
integer(I4P),     parameter :: HIST_ERRORBARS     = 3_I4P !< Clustered, with error bars.
real(R8P),        parameter :: SAMPLE_LENGTH = 3.0_R8P   !< Key sample length [font size].
integer(I4P),     parameter :: MAX_LINETYPES = 128_I4P !< Linetypes of `set linetype` (lw, dt, pt, ps).
real(R8P),        parameter :: CHAR_WIDTH    = 0.7_R8P   !< Character width [font size], gnuplot's character units (its
                                                        !< svg terminal's h_char).
real(R8P),        parameter :: CHAR_HEIGHT   = 1.5_R8P   !< Character height [font size], gnuplot's svg v_char (ascent,
                                                        !< descent and leading).
real(R8P),        parameter :: CAP_LENGTH    = 6.0_R8P   !< Error bar cap length [px].
character(len=*), parameter :: FRAME_COLOR   = 'black'   !< Border and tick color.
character(len=*), parameter :: GRID_COLOR    = '#a0a0a0' !< Grid line color.
character(len=*), parameter :: GRID_DASHES   = '2,3'     !< Grid line dash array.
character(len=*), parameter :: WINDOW_FILL   = 'white'   !< Readout window fill: the page background.
real(R8P),        parameter :: DIGIT_HEIGHT  = 2.5_R8P   !< Default readout digit height [font size].
real(R8P),        parameter :: COLORBOX_SIZE = 1.5_R8P   !< Color box width [font size].
character(len=*), parameter :: POLAR_STYLES  = 'a polar panel takes lines, points, linespoints, impulses, yerrorbars, '// &
                                               'labels, closed filledcurves, sectors, polygons, vectors and readouts, on the '// &
                                               'first axes' !<
                                                                                                              !< Polar styles.
integer(I4P),     parameter :: CIRCLE_SIDES  = 180_I4P   !< Sides of the polygon drawing a circle.
real(R8P),        parameter :: PI_R8         = 4.0_R8P * atan(1.0_R8P) !< pi.

type :: paxis_object
   !< A parallel axis (gnuplot `set paxis N`) of parallel axis plots and spider plots.
   type(axis_object)             :: axis  !< Range and ticks: autoscaled to the values without extension, no ticks.
   character(len=:), allocatable :: label !< Label of a spider plot axis, the item title if unallocated.
endtype paxis_object

type :: boxplot_style
   !< Layout of the boxplots, gnuplot `set style boxplot`.
   real(R8P)        :: range       = 1.5_R8P  !< Whiskers to the farthest point within `range` interquartile ranges.
   real(R8P)        :: fraction    = 0.0_R8P  !< If > 0, whiskers spanning this fraction of the points instead.
   logical          :: outliers    = .true.   !< Draw the points beyond the whiskers.
   integer(I4P)     :: pointtype   = 7_I4P    !< Point type of the outliers.
   logical          :: financebars = .false.  !< Drawn as finance bars, else as candlesticks.
   real(R8P)        :: median_width = -1.0_R8P !< Median line width [px]; negative: the box line width, 0: none.
   real(R8P)        :: separation  = 1.0_R8P  !< Distance between the boxplots of the factor levels.
   character(len=4) :: labels      = 'auto'   !< Factor names as x tick labels: `auto` (or `x`), `off`.
   logical          :: sorted      = .false.  !< Factor levels in sorted order, else in order of appearance.
endtype boxplot_style

type :: colorbox_object
   !< Color box settings, gnuplot `set colorbox`.
   logical   :: horizontal = .false.                  !< Gradient left to right, else bottom to top.
   logical   :: user       = .false.                  !< In the `origin`/`size` box, else at the default place.
   logical   :: border     = .true.                   !< Frame drawn.
   logical   :: invert     = .false.                  !< A vertical box with low values at the top.
   real(R8P) :: origin(2)  = [0.9_R8P, 0.2_R8P]       !< User box bottom left, canvas fractions from the bottom left.
   real(R8P) :: size(2)    = [0.05_R8P, 0.6_R8P]      !< User box width and height, canvas fractions.
endtype colorbox_object

type :: colormap_object
   !< A named colormap of a panel (gnuplot `set colormap new NAME`, `lc palette NAME`): a palette, mapped over its own
   !< range if set, else over the color axis.
   type(palette_object) :: palette               !< Colors.
   logical              :: ranged = .false.      !< Own range set (`set colormap NAME range [min:max]`).
   real(R8P)            :: range(2) = 0.0_R8P    !< That range.
endtype colormap_object

type :: pm3d_queue
   !< gnuplot's pm3d depth queue of a 3D view: polygons on the page (pm3d quadrangles, contourfill slices, zerrorfill,
   !< 3D boxes, splot polygons, depthorder objects), each with its depth, color and style, drawn farthest first.
   real(R8P), allocatable          :: x(:)          !< Corner abscissae [px].
   real(R8P), allocatable          :: y(:)          !< Corner ordinates [px].
   integer(I4P), allocatable       :: off(:)        !< First corner of each polygon (one more: the end).
   real(R8P), allocatable          :: d(:)          !< Depths.
   character(len=24), allocatable  :: c(:)          !< Colors.
   integer(I4P), allocatable       :: s(:)          !< Styles (indexes of `styles`, 0 none yet).
   type(style_object), allocatable :: styles(:)     !< Styles.
   integer(I4P)                    :: n = 0_I4P     !< Polygons.
   integer(I4P)                    :: nv = 0_I4P    !< Corners.
endtype pm3d_queue

type :: boundary_object
   !< gnuplot 6.0's boundary of a 2D panel on a vector device (boundary.c): the terminal's character cell and the room
   !< of each text around the plot area [px]. Widths are measured (foresight's metrics), where gnuplot counts characters.
   real(R8P) :: v = 0.0_R8P                  !< v_char.
   real(R8P) :: h = 0.0_R8P                  !< h_char.
   real(R8P) :: vtic = 0.0_R8P               !< v_tic: the x ticks' length.
   real(R8P) :: htic = 0.0_R8P               !< h_tic: the y ticks' length.
   real(R8P) :: xtic_height = 0.0_R8P        !< Outward x ticks.
   real(R8P) :: xtic_textheight = 0.0_R8P    !< x tick labels, with a line of gap.
   real(R8P) :: x2tic_height = 0.0_R8P       !< Outward x2 ticks.
   real(R8P) :: x2tic_textheight = 0.0_R8P   !< x2 tick labels.
   real(R8P) :: ytic_width = 0.0_R8P         !< Outward y ticks.
   real(R8P) :: ytic_textwidth = 0.0_R8P     !< y tick labels, with two characters of gap.
   real(R8P) :: y2tic_width = 0.0_R8P        !< Outward y2 ticks.
   real(R8P) :: y2tic_textwidth = 0.0_R8P    !< y2 tick labels.
   real(R8P) :: xlabel_textheight = 0.0_R8P  !< x label, less its offset up.
   real(R8P) :: x2label_textheight = 0.0_R8P !< x2 label.
   real(R8P) :: x2label_yoffset = 0.0_R8P    !< x2 label's offset up.
   real(R8P) :: ylabel_textwidth = 0.0_R8P   !< y label (rotated: its lines).
   real(R8P) :: y2label_textwidth = 0.0_R8P  !< y2 label.
   real(R8P) :: title_textheight = 0.0_R8P   !< Room above the plot for the title: a line of gap and its lines.
   real(R8P) :: title_v = 0.0_R8P            !< v_char of the title's font.
   logical   :: xticmode = .false.           !< x ticks set.
   logical   :: y2ticmode = .false.          !< y2 ticks set.
endtype boundary_object

type :: axes_state
   !< Plot panel.
   type(axis_object)                :: xaxis          !< Horizontal axis.
   type(axis_object)                :: yaxis          !< Vertical axis.
   type(axis_object)                :: y2axis         !< Second vertical axis, on the right: no ticks until set
                                                      !< (gnuplot), see `set_defaults`.
   logical                          :: y2_active = .false. !< The second y axis is drawn, set by `setup_axes`.
   type(axis_object)                :: x2axis         !< Second horizontal axis, on the top: no ticks until set
                                                      !< (gnuplot), see `set_defaults`.
   logical                          :: x2_active = .false. !< The second x axis is drawn, set by `setup_axes`.
   type(series_object), allocatable :: series(:)      !< Plotted series.
   character(len=:), allocatable    :: title          !< Panel title, empty for none.
   logical                          :: grid = .false. !< Draw grid lines at the major ticks.
   logical                          :: key  = .true.  !< Draw the key.
   character(len=6)                 :: key_h = 'right' !< Key horizontal position: left, center, right.
   character(len=6)                 :: key_v = 'top'   !< Key vertical position: top, center, bottom.
   logical                          :: key_box = .false. !< Draw a box around the key.
   logical                          :: key_reverse = .false. !< Samples left of the titles (gnuplot `reverse`).
   logical                          :: key_plain = .false. !< The key's texts as they are, not enhanced (`noenhanced`).
   logical                          :: title_plain = .false. !< The title as it is, not enhanced (`noenhanced`).
   logical                          :: label_plain(7) = .false. !< The x, y, y2, x2, r, z, cb labels as they are
                                                                !< (`noenhanced`).
   logical                          :: key_left = .false. !< Titles left-justified (gnuplot `Left`), else right.
   logical                          :: key_invert = .false. !< Entries in reverse order (gnuplot `invert`).
   logical                          :: key_opaque = .false. !< The key area painted over the plot (`opaque`).
   real(R8P)                        :: key_samplen = -1.0_R8P !< Sample length [character widths], negative for
                                                               !< foresight's (3 font sizes).
   real(R8P)                        :: key_extra = 0.0_R8P !< Width added to the titles [character widths], `width`.
   real(R8P)                        :: key_offset(2) = 0.0_R8P !< Key shift [characters], gnuplot `offset`.
   integer(I4P)                     :: key_offset_unit(2) = 0_I4P !< Its coordinates: 0 characters, 1 screen, 2 graph.
   real(R8P)                        :: key_spacing = 1.0_R8P !< Row spacing [rows], gnuplot `spacing`.
   real(R8P)                        :: point_scale = 1.0_R8P !< Point size of the series without their own, gnuplot
                                                             !< `set pointsize`.
   ! gnuplot `set linetype N lw dt pt ps`: the defaults of the series of linetype N (their colors are `linecolors`)
   real(R8P)                        :: lt_lw(MAX_LINETYPES) = -1.0_R8P !< Line widths, negative if not set.
   integer(I4P)                     :: lt_dt(MAX_LINETYPES) = 0_I4P    !< Dash types, 0 if not set.
   integer(I4P)                     :: lt_pt(MAX_LINETYPES) = -2_I4P   !< Point types, below -1 if not set.
   real(R8P)                        :: lt_ps(MAX_LINETYPES) = -1.0_R8P !< Point sizes, negative if not set.
   ! gnuplot `set timestamp`: the date and time in the bottom (top) left margin, upright or reading upward
   logical                          :: stamp = .false.        !< Timestamp drawn.
   logical                          :: stamp_top = .false.    !< In the top margin, else the bottom one.
   logical                          :: stamp_rotate = .false. !< Reading upward, in the left margin.
   real(R8P)                        :: stamp_offset(2) = 0.0_R8P !< Shift [characters, y up].
   type(font_object)                :: stamp_font                !< Font (`set timestamp font`).
   character(len=24)                :: stamp_color = ''       !< Text color, the frame's if blank.
   character(len=128)               :: stamp_format = '%a %b %d %H:%M:%S %Y' !< Time format (gnuplot's asctime).
   ! gnuplot `set clip`: the line segments with one or both ends out of the plot area drawn (their visible part), the
   ! points whose marker crosses the border hidden; gnuplot's defaults (`clip one`, no `clip two`), except that a
   ! marker crossing the border is cut there (gnuplot draws it whole)
   logical                          :: clip_one = .true.    !< Segments with one end out drawn (`clip one`).
   logical                          :: clip_two = .false.   !< Segments with both ends out drawn (`clip two`).
   logical                          :: clip_points = .false. !< Points whose marker crosses the border hidden.
   ! gnuplot `set jitter`: overlapping points of `with points` spread out (off when the spread is 0)
   real(R8P)                        :: jitter_spread = 0.0_R8P  !< Displacement multiplier, 0 for no jitter.
   real(R8P)                        :: jitter_overlap = 1.0_R8P !< Overlap criterion [characters, or y units].
   logical                          :: jitter_first = .false.   !< `overlap first`: in y axis units.
   real(R8P)                        :: jitter_wrap = 0.0_R8P    !< Largest displacement [characters], 0 for none.
   integer(I4P)                     :: jitter_style = 0_I4P     !< 0 swarm, 1 square, 2 vertical.
   real(R8P)                        :: key_height = 0.0_R8P !< Height added to the key [characters], `height`.
   integer(I4P)                     :: key_maxrows = 0_I4P !< Most rows of a vertical key (more: columns), 0 for one
                                                             !< column (gnuplot `maxrows`).
   integer(I4P)                     :: key_maxcols = 0_I4P !< Most columns of a horizontal key, 0 for as many as fit
                                                             !< (gnuplot `maxcols`).
   logical                          :: gnuplot_key = .false. !< gnuplot's key rules (the scripts'): a vertical key taller
                                                         !< than the panel wraps into columns, `samplen` adds a tick
                                                         !< length; the library's: one column, `samplen` alone.
   integer(I4P)                     :: key_columns = 0_I4P !< Columns of the key, 0 for the automatic layout
                                                             !< (gnuplot `columns N`).
   character(len=24)                :: key_tc = '' !< Title color: blank the frame's, `variable` each series' (`textcolor`).
   character(len=24)                :: key_box_lc = '' !< Box line color, the frame's if blank (`box lc`).
   real(R8P)                        :: key_box_lw = 1.0_R8P !< Box line width [px] (`box lw`).
   integer(I4P)                     :: key_box_dt = 1_I4P !< Box dash type (`box dt`), 1 solid.
   character(len=:), allocatable    :: key_title !< Key title, a row above the entries (gnuplot `set key title`).
   character(len=6)                 :: key_title_anchor = 'middle' !< Its anchor: `start` (gnuplot `left`), `middle`
                                                                 !< or `end` (`right`).
   real(R8P)                        :: title_offset(2) = 0.0_R8P !< Title shift [characters], `set title offset`.
   character(len=9)                 :: title_offset_system(2) = 'character' !< Its coordinate systems: `character`,
                                                                            !< `graph` (plot fractions), `screen`.
   character(len=6)                 :: title_anchor = 'middle' !< Title justification, `set title left|right`:
                                                               !< start, middle or end, at the centre.
   character(len=24)                :: title_color = ''        !< Title color, `set title tc`; empty for the text's.
   type(font_object)                :: title_font              !< Title font, `set title font "..."`.
   type(font_object)                :: label_font(7)           !< x, y, y2, x2, r, z, cb label fonts, `set xlabel font`.
   type(font_object)                :: cblabel_font            !< Color box label font, `set cblabel font`.
   type(font_object)                :: key_font                !< Key font (entries, and the title without its own),
                                                               !< `set key font`.
   type(font_object)                :: key_title_font          !< Key title font, `set key title "..." font "..."`,
                                                               !< unset for the key's (gnuplot's ktitle font).
   real(R8P)                        :: label_offset(2, 7) = 0.0_R8P !< x, y, y2, x2, r, z, cb label shifts [characters,
                                                                    !< y up], `set xlabel offset X,Y`.
   character(len=24)                :: label_color(7) = ''     !< x, y, y2, x2, r, z, cb label colors, `set xlabel tc`.
   logical                          :: label_rotated(7) = .false. !< x, y, y2, x2, r, z, cb labels rotated as given
                                                                  !< (`set xlabel rotate [by A]|norotate`), drawn so in
                                                                  !< 3D views.
   real(R8P)                        :: label_rotate(7) = 0.0_R8P  !< Their rotations [deg, counterclockwise].
   logical                          :: label_parallel(7) = .false. !< Along their axes in 3D views (`rotate parallel`).
   logical                          :: cblabel_norotate = .false. !< The color box label horizontal (`set cblabel
                                                                  !< norotate`; gnuplot's is vertical by default).
   logical                          :: cleared = .false. !< Its box painted with the page color first (gnuplot's `clear`
                                                         !< in a multiplot).
   real(R8P)                        :: margin_user(4) = -1.0_R8P !< Left, right, top, bottom margins set (gnuplot
                                                                  !< `set lmargin`...): characters, or a page fraction
                                                                  !< with `margin_screen`; negative: computed.
   logical                          :: margin_screen(4) = .false. !< The margin is `at screen F`: the border there.
   logical                          :: key_outside = .false. !< Key outside the plot area (gnuplot `outside`).
   character(len=6)                 :: key_margin = ''  !< `top` or `bottom` margin (gnuplot `above`, `below`), else
                                                        !< empty.
   logical                          :: key_horizontal = .false. !< Entries side by side, in rows.
   logical                          :: key_at = .false. !< Key placed at `key_xy` (gnuplot `set key at`).
   real(R8P)                        :: key_xy(2) = 0.0_R8P !< Key position, in `key_system` coordinates.
   character(len=6)                 :: key_system(2) = 'first' !< Coordinate systems of `key_xy`: `first`,
                                                               !< `second`, `graph`, `screen`.
   real(R8P)                        :: origin(2) = [0.0_R8P, 0.0_R8P] !< Bottom left corner, page fraction (`set origin`).
   real(R8P)                        :: size(2)   = [1.0_R8P, 1.0_R8P] !< Width, height, page fraction (`set size`).
   type(style_object)               :: fill_default     !< Fill of the filled styles, `set style fill` (its fill
                                                        !< components only).
   real(R8P)                        :: boxwidth = 0.0_R8P !< Box width, `set boxwidth`; 0 for auto (boxes touching).
   real(R8P)                        :: boxdepth = 0.0_R8P !< Box depth of `splot with boxes` (`set boxdepth`): 0 a
                                                          !< flat front face, -1 `square`.
   logical                          :: boxwidth_relative = .false. !< `boxwidth` scales the auto width.
   logical                          :: histogram_rowstacked = .false. !< Histograms stacked by row, else clustered.
   real(R8P)                        :: histogram_gap = 2.0_R8P !< Gap between clusters [bar slots].
   integer(I4P)                     :: histogram_mode = HIST_CLUSTERED !< Layout of the histograms: HIST_CLUSTERED,
                                                        !< HIST_ROWSTACKED, HIST_COLUMNSTACKED, HIST_ERRORBARS.
   real(R8P)                        :: histogram_lw = 0.0_R8P !< Error bar width of `errorbars` [px], 0: the series'.
   real(R8P)                        :: errorbar_size = 1.0_R8P !< Error bar and whisker cap length, in CAP_LENGTH
                                                               !< units (gnuplot `set errorbars SIZE`, 0 `small`).
   character(len=:), allocatable    :: hist_title_color  !< Color of the histogram group titles (`set style histogram
                                                         !< title tc`), the frame's if unallocated.
   real(R8P)                        :: hist_title_offset(2) = 0.0_R8P !< Their offset [characters, y upward].
   type(font_object)                :: hist_title_font                !< Their font (`title font "..."`).
   character(len=:), allocatable    :: errorbar_color    !< Error bar color (`set errorbars lc`), the series' if
                                                         !< unallocated.
   real(R8P)                        :: errorbar_lw = 0.0_R8P !< Error bar width [px] (`set errorbars lw`), 0: the
                                                             !< series'.
   integer(I4P)                     :: hist_group = 0_I4P   !< Group of the histograms plotted next (`newhistogram`).
   logical                          :: hist_at_set = .false. !< The next group starts at `hist_at`.
   real(R8P)                        :: hist_at = 0.0_R8P    !< Start of the next group.
   character(len=:), allocatable    :: hist_title           !< Title of the next group.
   integer(I4P)                     :: color_shift = 0_I4P  !< Shift of the default linetype colors of the next
                                                            !< series (gnuplot `newhistogram lt N`).
   type(palette_object)             :: palette          !< Palette of the images, `set palette`.
   character(len=9), allocatable    :: linecolors(:)    !< Linetype colors, `set colorsequence`; unallocated: gnuplot's.
   type(axis_object)                :: cbaxis         !< Color axis of the images, `set cbrange`; tight, see
                                                      !< `set_defaults`.
   logical                          :: colorbox = .true. !< Draw the color box of the images.
   type(colorbox_object)            :: cbox              !< Color box placement and look, `set colorbox`.
   real(R8P)                        :: canvas(2) = 0.0_R8P !< Page width and height being rendered [px].
   type(label_object), allocatable  :: notes(:)   !< Labels, gnuplot `set label`.
   type(arrow_object), allocatable  :: arrows(:)  !< Arrows, gnuplot `set arrow`.
   type(shape_object), allocatable  :: objects(:) !< Objects, gnuplot `set object`.
   type(pixmap_object), allocatable  :: pixmaps(:)       !< Images from PNG files, gnuplot `set pixmap`.
   real(R8P)                        :: x2_rise = 0.0_R8P   !< Height of the rotated x2 tick labels above their gap [px],
                                                           !< 0 if not rotated (set by `render` from the text widths).
   logical                          :: readout = .true. !< Draw the readouts.
   character(len=6)                 :: readout_h = 'left' !< Readout block horizontal position: left, center, right.
   character(len=6)                 :: readout_v = 'top'  !< Readout block vertical position: top, center, bottom.
   logical                          :: readout_horizontal = .false. !< Readouts side by side, else in a column.
   logical                          :: readout_opaque = .true. !< Window behind the readouts over a plot.
   real(R8P)                        :: readout_size = 0.0_R8P !< Digit height [px]; 0 for the default, which fills
                                                              !< a panel of readouts alone.
   logical                          :: polar = .false.   !< Polar coordinates (`set polar`): the series are theta:r.
   logical                          :: degrees = .false. !< Angles in degrees (`set angles degrees`), else radians.
   real(R8P)                        :: theta_origin = 0.0_R8P !< Direction of theta = 0 (`set theta`) [deg,
                                                              !< counterclockwise from the right].
   logical                          :: theta_clockwise = .false. !< Theta grows clockwise.
   logical                          :: three_d = .false. !< A 3D panel (gnuplot `splot`): its series have heights,
                                                         !< drawn through its view.
   type(axis_object)                :: zaxis             !< Height axis of a 3D panel: `zrange`, `ztics`, `zlabel`.
   type(view3d_object)              :: view3d            !< View of a 3D panel: `set view`, `set xyplane`.
   type(scene3d_object)             :: scene3d           !< Its scene, for an HTML page's mouse rotation.
   logical                          :: scene_on = .false. !< The scene being recorded (view3d_scene).
   logical                          :: layout_own = .false. !< A panel of a multiplot layout in its own `origin`,
                                                           !< `size` box (gnuplot: they override the layout for it).
   real(R8P)                        :: box3d(4) = -1.0_R8P !< gnuplot's panel box (`set origin`, `set size`: left,
                                                           !< bottom, width, height [page fractions]) where a 3D view
                                                           !< lies; negative: the rendering box.
   type(axis_object)                :: page_x            !< Page abscissa [px] of the projected series of a 3D view.
   type(axis_object)                :: page_y            !< Page ordinate [px, negated] of the projected series of a
                                                         !< 3D view.
   type(pm3d_object)                :: pm3d              !< pm3d settings of a 3D panel: `set pm3d`.
   type(contour_object)             :: contour           !< Contour settings of a 3D panel: `set contour`, `set
                                                         !< cntrparam`.
   type(dgrid3d_object)             :: dgrid3d           !< Gridding of the scattered 3D data: `set dgrid3d`.
   type(axis_object)                :: raxis             !< Radial axis: `rrange`, `rtics`.
   logical                          :: raxis_on = .true. !< Draw the radial axis (`set|unset raxis`).
   type(axis_object)                :: taxis             !< Angle range of the plotted functions, `trange`.
   type(tics_object)                :: ttics          !< Theta labels around the polar plot; none until set, see
                                                      !< `set_defaults`.
   real(R8P)                        :: grid_polar = 0.0_R8P !< Spoke step of the polar grid [deg]; 0: rectangular grid.
   integer(I4P)                     :: border = 31_I4P   !< Border sides (gnuplot mask): 1 bottom, 2 left, 4 top, 8
                                                         !< right.
   logical                          :: border_polar = .false. !< Circle at the largest r (`set border polar`).
   real(R8P)                        :: ratio = 0.0_R8P   !< Plot area height over width (`set size ratio`, `square` is
                                                         !< 1); 0 for none; negative -R: a y unit R x units long
                                                         !< (`ratio -1`, equal units).
   type(boxplot_style)              :: boxplot           !< Layout of the boxplots, `set style boxplot`.
   type(paxis_object), allocatable  :: paxes(:)          !< Parallel axes p1, p2, ... (`set paxis`), as many as set.
   logical                          :: spiderplot = .false. !< Spider plot coordinates (`set spiderplot`).
   type(style_object)               :: spider_style      !< Polygons of the spider plots (`set style spiderplot`).
   logical                          :: grid_spider = .false. !< Web of the spider plot (`set grid spiderplot`).
   logical                          :: grid_lines(6) = .false. !< Grid lines at the x, y, x2, y2 major ticks and the x, y
                                                               !< minor ticks (gnuplot `set grid x y x2 y2 mx my`);
                                                               !< none: x and y.
   logical                          :: grid_front = .false. !< Grid over the data (gnuplot `set grid front`).
   character(len=:), allocatable    :: border_lc !< Border line color, unallocated for the theme's frame color.
   real(R8P)                        :: border_lw = 1.0_R8P !< Border line width [px].
   integer(I4P)                     :: border_dt = 1_I4P   !< Border dash type, 1 solid.
   logical                          :: zero_axes(4) = .false. !< Lines at y = 0, x = 0, y2 = 0, x2 = 0 (gnuplot
                                                              !< `set xzeroaxis`, `yzeroaxis`, `x2zeroaxis`, `y2zeroaxis`).
   character(len=:), allocatable    :: zero_lc !< Zero axes line color, unallocated for the frame color.
   real(R8P)                        :: zero_lw = 1.0_R8P !< Zero axes line width [px].
   integer(I4P)                     :: zero_dt = 3_I4P   !< Zero axes dash type, gnuplot's dots (lt 0) by default.
   character(len=:), allocatable    :: grid_lc  !< Grid line color, unallocated for the theme's.
   real(R8P)                        :: grid_lw = 0.5_R8P !< Grid line width [px].
   integer(I4P)                     :: grid_dt = 0_I4P   !< Grid dash type, 0 for foresight's dots.
   logical                          :: grid_cb(2) = .false. !< Grid lines across the color box at its major and minor
                                                            !< ticks (`set grid cb mcb`).
   type(shape_object), allocatable  :: walls(:)           !< The grid walls of a 3D view (`set wall y0|x0|y1|x1|z0`), 5 once
                                                           !< set (allocatable: nvfortran 26.9 copies a fixed array of them
                                                           !< shallowly, freeing their points twice).
   logical                          :: wall_on(5) = .false. !< Those drawn.
   integer(I4P)                     :: cfill_mode = 0_I4P  !< `set contourfill`: 0 `auto N`, 1 `ztics`, 2 `cbtics`.
   integer(I4P)                     :: cfill_n = 5_I4P     !< `set contourfill auto N`: the slices.
   integer(I4P)                     :: cfill_lt = -1_I4P   !< `set contourfill firstlinetype N` (-1: `palette`).
   logical                          :: title_boxed = .false.   !< Title on the background (`set title boxed`).
   logical                          :: hist_title_boxed = .false. !< Histogram group titles on the background.
   integer(I4P)                     :: label_boxed = 0_I4P !< Axis labels on the background (`set xlabel boxed`):
                                                         !< bit k-1 for label k (x, y, y2, x2).
   logical                          :: link_x2 = .false. !< x2 linked to x (gnuplot `set link x2`): its range x's.
   logical                          :: link_y2 = .false. !< y2 linked to y (`set link y2`).
   logical                          :: link_x2_via = .false. !< The x2 link maps through `link_maps(1:2)`.
   logical                          :: link_y2_via = .false. !< The y2 link maps through `link_maps(3:4)`.
   type(dash_table)                 :: dashes          !< The figure's custom dash patterns, copied when it is drawn.
   type(expression_object), allocatable :: link_maps(:) !< `via` and `inverse` of x2 (1, 2) and y2 (3, 4), of x (y);
                                                        !< of the nonlinear x (5, 6) and y (7, 8), of their values.
   logical                          :: nonlinear_x = .false. !< x a nonlinear axis (gnuplot `set nonlinear x`), maps 5, 6.
   logical                          :: nonlinear_y = .false. !< y a nonlinear axis, maps 7, 8.
   logical                          :: abort_on_error = .true. !< Stop on invalid input; false records status instead.
   integer(I4P)                     :: err_stat = 0_I4P        !< First recorded error status (0 = ok).
   character(len=256)               :: err_msg = ''            !< First recorded error message.
   ! last: with a component after it, nvfortran 26.9 -O2 crashed the copies of the panels (multiplot, scripts)
   type(colormap_object), allocatable :: colormaps(:) !< Named colormaps of the series (`colormap` index).
   contains
      procedure, pass(self) :: drop_last
      procedure, pass(self) :: resample
      procedure, pass(self) :: last_drawable
      procedure, pass(self) :: data_extent
      procedure, pass(self) :: series_extent
      procedure, pass(self) :: axes_extent
      procedure, pass(self) :: x2_room
      procedure, pass(self) :: set_defaults
      procedure, pass(self) :: xlabels_extent
      procedure, pass(self) :: group_rows
      procedure, pass(self) :: stacked_column
      procedure, pass(self) :: stack_names
      procedure, pass(self) :: page_angle
      procedure, pass(self) :: key_sample
      procedure, pass(self) :: grid_dash_array
      procedure, pass(self) :: key_place
      procedure, pass(self) :: has_title
      procedure, pass(self) :: title_rows
      procedure, pass(self) :: is_readout
      procedure, pass(self) :: has_image
      procedure, pass(self) :: colorbox_width
      procedure, pass(self) :: colorbox_height
      procedure, pass(self) :: mask_polygons
endtype axes_state

contains
   pure function tick_length(tics, major) result(length)
   !< Length of a major or minor tick of an axis [px]: the major length (the device's v_tic or h_tic, `tics%length`)
   !< times the axis' scale (gnuplot `set tics scale`).
   type(tics_object), intent(in) :: tics   !< Axis tick settings.
   logical,           intent(in) :: major  !< A major tick.
   real(R8P)                     :: length !< Length.

   length = tics%length * merge(tics%scale(1), tics%scale(2), major)
   endfunction tick_length


   pure function out_shift(tics) result(shift)
   !< Room outward ticks take beyond the border [px], 0 for inward ones.
   type(tics_object), intent(in) :: tics  !< Axis tick settings.
   real(R8P)                     :: shift !< Room.

   shift = merge(tick_length(tics, .true.), 0.0_R8P, tics%out)
   endfunction out_shift


   pure subroutine data_extent(self, xmin, xmax, ymin, ymax, found)
   !< Extent of the series points placeable on their axes, the whole data before any range is set: x over the series on
   !< the first x axis, y per axis (1 the first, 2 the second); see `axes_extent`.
   class(axes_state), intent(in)  :: self      !< Panel.
   real(R8P),          intent(out) :: xmin      !< Smallest abscissa, first x axis.
   real(R8P),          intent(out) :: xmax      !< Largest abscissa, first x axis.
   real(R8P),          intent(out) :: ymin(2)   !< Smallest ordinate, per y axis.
   real(R8P),          intent(out) :: ymax(2)   !< Largest ordinate, per y axis.
   logical,            intent(out) :: found(2)  !< Any placeable point, per y axis.
   real(R8P)                       :: x0(2)     !< Smallest abscissa, per x axis.
   real(R8P)                       :: x1(2)     !< Largest abscissa, per x axis.
   logical                         :: xfound(2) !< Any placeable point, per x axis.

   call self%axes_extent(x0, x1, ymin, ymax, found, xfound)
   xmin = x0(1)
   xmax = x1(1)
   endsubroutine data_extent


   pure subroutine axes_extent(self, xmin, xmax, ymin, ymax, found, xfound)
   !< Extent of the series points placeable on their axes, the whole data before any range is set, per axis (1 the
   !< first, 2 the second): x over the series on each x axis, y over the series on each y axis.
   class(axes_state), intent(in)  :: self      !< Panel.
   real(R8P),          intent(out) :: xmin(2)   !< Smallest abscissa, per x axis.
   real(R8P),          intent(out) :: xmax(2)   !< Largest abscissa, per x axis.
   real(R8P),          intent(out) :: ymin(2)   !< Smallest ordinate, per y axis.
   real(R8P),          intent(out) :: ymax(2)   !< Largest ordinate, per y axis.
   logical,            intent(out) :: found(2)  !< Any placeable point, per y axis.
   logical,            intent(out) :: xfound(2) !< Any placeable point, per x axis.
   integer(I4P)                    :: s         !< Series counter.

   xmin = huge(1.0_R8P)
   xmax = -huge(1.0_R8P)
   ymin = huge(1.0_R8P)
   ymax = -huge(1.0_R8P)
   found = .false.
   xfound = .false.
   if (.not. allocated(self%series)) return
   do s = 1_I4P, size(self%series, kind=I4P)
      if (self%is_readout(s)) cycle
      call self%series_extent(s, .false., xmin, xmax, ymin, ymax, found, xfound)
   enddo
   endsubroutine axes_extent


   pure subroutine series_extent(self, s, windowed, xmin, xmax, ymin, ymax, found, xfound)
   !< Widen the extent of the axes of the `s`-th series (index 1 the first axis, 2 the second) to its placeable points;
   !< `windowed`: only the points inside the range of its x axis (y autoscaling, as gnuplot).
   class(axes_state), intent(in)    :: self      !< Panel.
   integer(I4P),       intent(in)    :: s         !< Series index.
   logical,            intent(in)    :: windowed  !< Count only the points inside the x range.
   real(R8P),          intent(inout) :: xmin(2)   !< Smallest abscissa, per x axis.
   real(R8P),          intent(inout) :: xmax(2)   !< Largest abscissa, per x axis.
   real(R8P),          intent(inout) :: ymin(2)   !< Smallest ordinate, per y axis.
   real(R8P),          intent(inout) :: ymax(2)   !< Largest ordinate, per y axis.
   logical,            intent(inout) :: found(2)  !< Any placeable point, per y axis.
   logical,            intent(inout) :: xfound(2) !< Any placeable point, per x axis.
   logical                           :: hit       !< The series has a counted point.
   integer(I4P)                      :: kx        !< x axis of the series: 1 or 2.
   integer(I4P)                      :: ky        !< y axis of the series: 1 or 2.
   real(R8P)                         :: ysave(2)  !< y extent before the series (a noautoscale boxplot).
   logical                           :: fsave     !< Its found flag.

   ! gnuplot `noautoscale`: the series out of the autoscaling; a boxplot still widens x (gnuplot's
   ! boxplot_range_fiddling places every box), its y left out
   if (self%series(s)%noautoscale .and. self%series(s)%style%with /= WITH_BOXPLOT) return
   kx = merge(2_I4P, 1_I4P, self%series(s)%x2)
   ky = merge(2_I4P, 1_I4P, self%series(s)%y2)
   ysave = [ymin(ky), ymax(ky)]
   fsave = found(ky)
   hit = .false.
   if (kx == 2_I4P) then
      if (ky == 2_I4P) then
         call widen(self%x2axis, self%y2axis, xmin(kx), xmax(kx), ymin(ky), ymax(ky), hit)
      else
         call widen(self%x2axis, self%yaxis, xmin(kx), xmax(kx), ymin(ky), ymax(ky), hit)
      endif
   elseif (ky == 2_I4P) then
      call widen(self%xaxis, self%y2axis, xmin(kx), xmax(kx), ymin(ky), ymax(ky), hit)
   else
      call widen(self%xaxis, self%yaxis, xmin(kx), xmax(kx), ymin(ky), ymax(ky), hit)
   endif
   found(ky) = found(ky) .or. hit
   xfound(kx) = xfound(kx) .or. hit
   ! 3D boxes deep along y (`set boxdepth D`): y autoscaled over y - D to y + D, gnuplot's plot3d
   if (self%boxdepth > 0.0_R8P .and. self%series(s)%style%with == WITH_BOXES .and. allocated(self%series(s)%z)) &
      call deep_boxes(ymin(ky), ymax(ky), found(ky))
   if (self%series(s)%noautoscale) then
      ymin(ky) = ysave(1)
      ymax(ky) = ysave(2)
      found(ky) = fsave
   endif
   contains
      pure subroutine widen(xaxis, yaxis, x0, x1, y0, y1, any)
      !< Widen by the series against its axes; the extent is an argument: a pure procedure defines no host-associated
      !< variable (F2018 C1594).
      type(axis_object), intent(in)    :: xaxis !< Horizontal axis.
      type(axis_object), intent(in)    :: yaxis !< Vertical axis.
      real(R8P),         intent(inout) :: x0    !< Smallest abscissa.
      real(R8P),         intent(inout) :: x1    !< Largest abscissa.
      real(R8P),         intent(inout) :: y0    !< Smallest ordinate.
      real(R8P),         intent(inout) :: y1    !< Largest ordinate.
      logical,           intent(inout) :: any   !< A counted point.
      real(R8P)                        :: window(2) !< The x window.

      if (windowed) then
         ! the window through a variable: no argument temporary
         window = [xaxis%lo, xaxis%hi]
         call self%series(s)%extent(xaxis, yaxis, x0, x1, y0, y1, any, xwindow=window)
      else
         call self%series(s)%extent(xaxis, yaxis, x0, x1, y0, y1, any)
      endif
      endsubroutine widen

      pure subroutine deep_boxes(y0, y1, any)
      !< Widen the y extent by the box depth about each point (inside the x range when `windowed`).
      real(R8P), intent(inout) :: y0  !< Smallest ordinate.
      real(R8P), intent(inout) :: y1  !< Largest ordinate.
      logical,   intent(inout) :: any !< A counted point.
      integer(I4P)             :: i   !< Point counter.

      do i = 1_I4P, min(size(self%series(s)%x, kind=I4P), size(self%series(s)%y, kind=I4P))
         if (.not. (ieee_is_finite(self%series(s)%x(i)) .and. ieee_is_finite(self%series(s)%y(i)))) cycle
         if (windowed) then
            if (self%series(s)%x(i) < min(self%xaxis%lo, self%xaxis%hi) .or. &
                self%series(s)%x(i) > max(self%xaxis%lo, self%xaxis%hi)) cycle
         endif
         y0 = min(y0, self%series(s)%y(i) - self%boxdepth)
         y1 = max(y1, self%series(s)%y(i) + self%boxdepth)
         any = .true.
      enddo
      endsubroutine deep_boxes
   endsubroutine series_extent


   pure subroutine set_defaults(self)
   !< Settings of a new panel that its components' default initialization does not give: the second y axis without
   !< ticks (nor mirror) until set, the color axis tight to the values, no theta labels until set. Set here, where a
   !< panel is made, not as component initializers: nvfortran 26.9 stops on a structure constructor of `axis_object` or
   !< `tics_object` (deferred-length character components) in a component's default initialization.
   class(axes_state), intent(inout) :: self !< Panel.

   self%y2axis%tics%mode = TICS_NONE
   self%y2axis%tics%mirror = .false.
   self%x2axis%tics%mode = TICS_NONE
   self%x2axis%tics%mirror = .false.
   self%cbaxis%tight = .true.
   self%ttics%mode = TICS_NONE
   ! the z ticks of the 3D views not mirrored (gnuplot's `set ztics border nomirror`)
   self%zaxis%tics%mirror = .false.
   endsubroutine set_defaults


   pure subroutine rotated_anchor(p, base, angle, font_size, x, y, band)
   !< Anchor of an x tick label rotated by `angle` [deg, counterclockwise] at the tick abscissa `p` [px], hanging from
   !< `base` [px]: its glyph band centred on the tick, `band` below the base (gnuplot: h_char), else GAP below it as an
   !< upright label.
   real(R8P), intent(in)           :: p         !< Tick abscissa [px].
   real(R8P), intent(in)           :: base      !< Ordinate the labels hang from [px].
   real(R8P), intent(in)           :: angle     !< Label angle [deg].
   real(R8P), intent(in)           :: font_size !< Font size [px].
   real(R8P), intent(out)          :: x         !< Anchor abscissa [px].
   real(R8P), intent(out)          :: y         !< Anchor ordinate [px].
   real(R8P), intent(in), optional :: band      !< The glyph band's centre below the base [px].
   real(R8P)                       :: g         !< Gap used [px].

   g = GAP + 0.35_R8P * font_size
   if (present(band)) g = band
   x = p + 0.35_R8P * font_size * sin(angle * PI_R8 / 180.0_R8P)
   y = base + g + 0.35_R8P * font_size * cos(angle * PI_R8 / 180.0_R8P)
   endsubroutine rotated_anchor


   pure subroutine y_rotated_anchor(tics, base, p, second, font_size, x, y, anchor)
   !< Baseline anchor and text anchor of a y (`second`: y2) tick label rotated by `tics%rotate` [deg, counterclockwise] at
   !< the tick ordinate `p` [px], `base` the border (moved by outward ticks) [px], as gnuplot 6.0's svg places them:
   !< `rotate` (justified `center`, 90 degrees) reads upward centred on the tick, its baseline 1.925 (y2: 1.825) font
   !< sizes out of the border; `rotate by A` has its glyph band centred on the tick, from a point 1.253 (y2: 1.5) font
   !< sizes out, right-justified (y2: left) unless justified.
   type(tics_object), intent(in)  :: tics      !< Axis tick settings.
   real(R8P),         intent(in)  :: base      !< Border abscissa, moved by outward ticks [px].
   real(R8P),         intent(in)  :: p         !< Tick ordinate [px].
   logical,           intent(in)  :: second    !< The y2 axis.
   real(R8P),         intent(in)  :: font_size !< Font size [px].
   real(R8P),         intent(out) :: x         !< Baseline anchor abscissa [px].
   real(R8P),         intent(out) :: y         !< Baseline anchor ordinate [px].
   character(len=6),  intent(out) :: anchor    !< `start`, `middle` or `end`.
   real(R8P)                      :: a         !< Angle [rad].

   if (trim(tics%justify) == 'center' .and. tics%rotate == 90.0_R8P) then
      anchor = 'middle'
      x = base - 1.925_R8P * font_size
      if (second) x = base + 1.825_R8P * font_size
      y = p
      return
   endif
   anchor = tics%anchor()
   if (len_trim(tics%justify) == 0) anchor = trim(merge('start', 'end  ', second))
   a = tics%rotate * PI_R8 / 180.0_R8P
   x = base - 1.253_R8P * font_size
   if (second) x = base + 1.5_R8P * font_size
   x = x + 0.35_R8P * font_size * sin(a)
   y = p + 0.35_R8P * font_size * cos(a)
   endsubroutine y_rotated_anchor


   pure function rotated_span(width, angle, anchor, font_size) result(span)
   !< Leftmost and rightmost page abscissae [px] from its baseline anchor of a label `width` [px] wide rotated by
   !< `angle` [deg, counterclockwise] with `anchor`, its glyphs from 0.25 font sizes below the baseline to 0.75 above.
   real(R8P),        intent(in) :: width     !< Label width [px].
   real(R8P),        intent(in) :: angle     !< Angle [deg].
   character(len=*), intent(in) :: anchor    !< `start`, `middle` or `end`.
   real(R8P),        intent(in) :: font_size !< Font size [px].
   real(R8P)                    :: span(2)   !< Leftmost, rightmost [px].
   real(R8P)                    :: s(2)      !< Text extent along the baseline [px].
   real(R8P)                    :: t(2)      !< Glyph band across it [px].
   real(R8P)                    :: c(4)      !< Corner abscissae [px].
   real(R8P)                    :: a         !< Angle [rad].

   select case (trim(anchor))
   case ('end')
      s = [-width, 0.0_R8P]
   case ('middle')
      s = [-0.5_R8P * width, 0.5_R8P * width]
   case default
      s = [0.0_R8P, width]
   endselect
   t = [-0.25_R8P * font_size, 0.75_R8P * font_size]
   a = angle * PI_R8 / 180.0_R8P
   c = [s(1) * cos(a) - t(1) * sin(a), s(1) * cos(a) - t(2) * sin(a), s(2) * cos(a) - t(1) * sin(a), &
        s(2) * cos(a) - t(2) * sin(a)]
   span = [minval(c), maxval(c)]
   endfunction rotated_span


   pure function rotated_extent(width, angle, anchor, font_size) result(extent)
   !< Extent of an x tick label `width` [px] wide rotated by `angle` [deg] with `anchor`, from its tick at the base
   !< ordinate (see `rotated_anchor`): depth below the base, then reach left and right of the tick [px]; the glyphs
   !< from 0.25 font sizes below the baseline to 0.75 above.
   real(R8P),        intent(in) :: width     !< Label width [px].
   real(R8P),        intent(in) :: angle     !< Label angle [deg].
   character(len=*), intent(in) :: anchor    !< `start`, `end` or `middle`.
   real(R8P),        intent(in) :: font_size !< Font size [px].
   real(R8P)                    :: extent(3) !< Depth, left reach, right reach [px].
   real(R8P)                    :: s(2)      !< Baseline ends from the anchor [px].
   real(R8P)                    :: t(2)      !< Glyph bottom and top from the baseline [px].
   real(R8P)                    :: c         !< Cosine of the angle.
   real(R8P)                    :: n         !< Sine of the angle.
   real(R8P)                    :: ax        !< Anchor abscissa from the tick [px].
   real(R8P)                    :: ay        !< Anchor ordinate from the base [px].
   real(R8P)                    :: x         !< Corner abscissa from the tick [px].
   real(R8P)                    :: y         !< Corner ordinate from the base [px].
   integer(I4P)                 :: i         !< Baseline end counter.
   integer(I4P)                 :: j         !< Glyph side counter.

   select case (trim(anchor))
   case ('end')
      s = [-width, 0.0_R8P]
   case ('middle')
      s = [-0.5_R8P * width, 0.5_R8P * width]
   case default
      s = [0.0_R8P, width]
   endselect
   t = [-0.25_R8P * font_size, 0.75_R8P * font_size]
   c = cos(angle * PI_R8 / 180.0_R8P)
   n = sin(angle * PI_R8 / 180.0_R8P)
   call rotated_anchor(0.0_R8P, 0.0_R8P, angle, font_size, ax, ay)
   extent = [ay, 0.0_R8P, 0.0_R8P]
   do i = 1_I4P, 2_I4P
      do j = 1_I4P, 2_I4P
         ! the text runs along (cos, -sin) on the page, its glyphs rise along (-sin, -cos)
         x = ax + s(i) * c - t(j) * n
         y = ay - s(i) * n - t(j) * c
         extent = [max(extent(1), y), max(extent(2), -x), max(extent(3), x)]
      enddo
   enddo
   endfunction rotated_extent


   pure function rotated_rise(width, angle, anchor, font_size) result(rise)
   !< Lowest and highest page ordinates [px, downward] from its anchor of a tick label `width` [px] wide rotated by
   !< `angle` [deg, counterclockwise] with `anchor` (`start`, `end`, `middle`): the glyphs from 0.25 font sizes below
   !< the baseline to 0.75 above, as `rotated_extent`.
   real(R8P),        intent(in) :: width     !< Label width [px].
   real(R8P),        intent(in) :: angle     !< Label angle [deg].
   character(len=*), intent(in) :: anchor    !< `start`, `end` or `middle`.
   real(R8P),        intent(in) :: font_size !< Font size [px].
   real(R8P)                    :: rise(2)   !< Lowest (largest) and highest (smallest) ordinate [px].
   real(R8P)                    :: s(2)      !< Baseline ends from the anchor [px].
   real(R8P)                    :: t(2)      !< Glyph bottom and top from the baseline [px].
   real(R8P)                    :: y         !< Corner ordinate [px].
   integer(I4P)                 :: i         !< Baseline end counter.
   integer(I4P)                 :: j         !< Glyph side counter.

   select case (trim(anchor))
   case ('end')
      s = [-width, 0.0_R8P]
   case ('middle')
      s = [-0.5_R8P * width, 0.5_R8P * width]
   case default
      s = [0.0_R8P, width]
   endselect
   t = [-0.25_R8P * font_size, 0.75_R8P * font_size]
   rise = [-huge(1.0_R8P), huge(1.0_R8P)]
   do i = 1_I4P, 2_I4P
      do j = 1_I4P, 2_I4P
         ! the text runs along (cos, -sin) on the page, its glyphs rise along (-sin, -cos)
         y = -s(i) * sin(angle * PI_R8 / 180.0_R8P) - t(j) * cos(angle * PI_R8 / 180.0_R8P)
         rise = [max(rise(1), y), min(rise(2), y)]
      enddo
   enddo
   endfunction rotated_rise


   pure function rotated_reach(width, angle, anchor, font_size) result(reach)
   !< Reach right of its tick [px] of an x2 tick label `width` [px] wide rotated by `angle` [deg] with `anchor`, drawn
   !< 0.35 font sizes times the sine of the angle right of the tick (see `draw_frame`).
   real(R8P),        intent(in) :: width     !< Label width [px].
   real(R8P),        intent(in) :: angle     !< Label angle [deg].
   character(len=*), intent(in) :: anchor    !< `start`, `end` or `middle`.
   real(R8P),        intent(in) :: font_size !< Font size [px].
   real(R8P)                    :: reach     !< Reach [px].
   real(R8P)                    :: s(2)      !< Baseline ends from the anchor [px].
   real(R8P)                    :: t(2)      !< Glyph bottom and top from the baseline [px].
   real(R8P)                    :: c         !< Cosine.
   real(R8P)                    :: n         !< Sine.
   integer(I4P)                 :: i         !< Counter.
   integer(I4P)                 :: j         !< Counter.

   select case (trim(anchor))
   case ('end')
      s = [-width, 0.0_R8P]
   case ('middle')
      s = [-0.5_R8P * width, 0.5_R8P * width]
   case default
      s = [0.0_R8P, width]
   endselect
   t = [-0.25_R8P * font_size, 0.75_R8P * font_size]
   c = cos(angle * PI_R8 / 180.0_R8P)
   n = sin(angle * PI_R8 / 180.0_R8P)
   reach = 0.0_R8P
   do i = 1_I4P, 2_I4P
      do j = 1_I4P, 2_I4P
         reach = max(reach, 0.35_R8P * font_size * n + s(i) * c - t(j) * n)
      enddo
   enddo
   endfunction rotated_reach


   pure function x2labels_rise(self, backend, font_size) result(height)
   !< Height [px] of the rotated x2 tick labels, the largest over the major ticks (see `rotated_rise`); 0 if they are
   !< not rotated, or the device writes text horizontally.
   class(axes_state),    intent(in) :: self      !< Panel.
   class(backend_object), intent(in) :: backend   !< Output device, for text widths.
   real(R8P),             intent(in) :: font_size !< Font size [px].
   real(R8P)                         :: height    !< Height [px].
   real(R8P)                         :: r(2)      !< Rise of a label [px].
   integer(I4P)                      :: t         !< Tick counter.

   height = 0.0_R8P
   if (.not. (self%x2_active .and. backend%rotates_text() .and. self%x2axis%tics%rotate /= 0.0_R8P)) return
   if (.not. allocated(self%x2axis%ticks)) return
   do t = 1_I4P, size(self%x2axis%ticks, kind=I4P)
      if (.not. self%x2axis%ticks(t)%major) cycle
      r = rotated_rise(backend%text_width(self%x2axis%ticks(t)%label, self%x2axis%ticks(t)%sup, font_size), &
                       self%x2axis%tics%rotate, self%x2axis%tics%anchor(), font_size)
      height = max(height, r(1) - r(2))
   enddo
   endfunction x2labels_rise


   pure function x2_room(self, font_size) result(room)
   !< Room above the top border of the second x axis [px]: its outward ticks, its tick labels row and its label.
   class(axes_state), intent(in) :: self      !< Panel.
   real(R8P),          intent(in) :: font_size !< Font size [px].
   real(R8P)                      :: room      !< Room [px].

   room = 0.0_R8P
   if (self%x2_active) then
      if (self%x2axis%tics%out .and. size(self%x2axis%ticks) > 0) room = tick_length(self%x2axis%tics, .true.)
      if (any(self%x2axis%ticks%major)) room = room + GAP + merge(self%x2_rise, LINE_HEIGHT * font_size, &
                                                                   self%x2_rise > 0.0_R8P)
   endif
   ! the x2 label's row, more for an offset up, as gnuplot's boundary
   if (self%x2axis%has_label()) room = room + max(0.0_R8P, LINE_HEIGHT * self%label_font(4)%size_px(font_size) + GAP + &
                                                  self%label_offset(2, 4) * CHAR_HEIGHT * font_size)
   endfunction x2_room


   pure function stacked_column(self, s) result(yes)
   !< Whether series `s` is a column stack (columnstacked histograms): its rows, not its title, make the key.
   class(axes_state), intent(in) :: self !< Panel.
   integer(I4P),       intent(in) :: s    !< Series index.
   logical                        :: yes  !< A column stack.

   yes = self%series(s)%style%with == WITH_HISTOGRAMS .and. self%histogram_mode == HIST_COLUMNSTACKED
   endfunction stacked_column


   pure function stack_names(self) result(s)
   !< The last column stack with row names (gnuplot `key(N)`), 0 if none: its rows make the key.
   class(axes_state), intent(in) :: self !< Panel.
   integer(I4P)                   :: s    !< Series index.

   do s = size(self%series, kind=I4P), 1_I4P, -1_I4P
      if (.not. self%stacked_column(s)) cycle
      if (allocated(self%series(s)%texts)) return
   enddo
   s = 0_I4P
   endfunction stack_names


   pure function group_rows(self) result(rows)
   !< 1 if a histogram group has a title (gnuplot `newhistogram "title"`), a line below the x tick labels; else 0.
   class(axes_state), intent(in) :: self !< Panel.
   integer(I4P)                   :: rows !< Lines.
   integer(I4P)                   :: s    !< Series counter.

   rows = 0_I4P
   if (.not. allocated(self%series)) return
   do s = 1_I4P, size(self%series, kind=I4P)
      if (self%series(s)%style%with /= WITH_HISTOGRAMS) cycle
      if (.not. allocated(self%series(s)%hist_title)) cycle
      if (len(self%series(s)%hist_title) > 0) rows = 1_I4P
   enddo
   endfunction group_rows


   pure function xlabels_extent(self, backend, font_size) result(extent)
   !< Depth below the base, reach left and right of the tick [px] of the rotated x tick labels, the largest over the
   !< major ticks (see `rotated_extent`); zero without labels.
   class(axes_state),    intent(in) :: self      !< Panel.
   class(backend_object), intent(in) :: backend   !< Output device, for text widths.
   real(R8P),             intent(in) :: font_size !< Font size [px].
   real(R8P)                         :: extent(3) !< Depth, left reach, right reach [px].
   integer(I4P)                      :: t         !< Tick counter.

   extent = 0.0_R8P
   do t = 1_I4P, size(self%xaxis%ticks, kind=I4P)
      if (.not. self%xaxis%ticks(t)%major) cycle
      extent = max(extent, rotated_extent(backend%text_width(self%xaxis%ticks(t)%label, self%xaxis%ticks(t)%sup, &
                                                             font_size), self%xaxis%tics%rotate, &
                                          self%xaxis%tics%anchor(), font_size))
   enddo
   endfunction xlabels_extent


   subroutine mask_polygons(self, mx, my)
   !< The polygons of the panel's last `with mask` item (NaN separated: its blocks, or scans), none without one; gnuplot
   !< keeps the last mask read.
   class(axes_state),     intent(in)  :: self  !< Panel.
   real(R8P), allocatable, intent(out) :: mx(:) !< Polygons abscissae.
   real(R8P), allocatable, intent(out) :: my(:) !< Polygons ordinates.
   integer(I4P)                        :: s     !< Series counter.

   allocate(mx(0), my(0))
   do s = size(self%series, kind=I4P), 1_I4P, -1_I4P
      if (self%series(s)%style%with /= WITH_MASK) cycle
      mx = self%series(s)%x
      my = self%series(s)%y
      exit
   enddo
   endsubroutine mask_polygons


   function series_palette(self, s, p) result(pal)
   !< The palette of the series `s`: its named colormap (`fc palette NAME`, `lc palette NAME`), else `p`; a colormap
   !< read reversed while the current palette is `negative` (gnuplot's cb2gray flips the gray before the lookup).
   class(axes_state),   intent(in) :: self !< Panel.
   integer(I4P),         intent(in) :: s    !< Series.
   type(palette_object), intent(in) :: p    !< Panel palette.
   type(palette_object)             :: pal  !< Palette.

   pal = p
   if (self%series(s)%colormap > 0_I4P .and. allocated(self%colormaps)) then
      if (self%series(s)%colormap <= size(self%colormaps, kind=I4P)) then
         pal = self%colormaps(self%series(s)%colormap)%palette
         if (p%negative) pal%negative = .not. pal%negative
      endif
   endif
   endfunction series_palette


   pure function in_set_range(axis, v) result(inside)
   !< Whether `v` lies within the range set on `axis` (both ends fixed; else any value), gnuplot's INRANGE.
   type(axis_object), intent(in) :: axis   !< Axis.
   real(R8P),         intent(in) :: v      !< Value.
   logical                       :: inside !< Within.

   inside = .true.
   if (axis%min_fixed .and. axis%max_fixed) &
      inside = v >= min(axis%min_user, axis%max_user) .and. v <= max(axis%min_user, axis%max_user)
   endfunction in_set_range


   pure function axis_markup(axis) result(yes)
   !< Whether a tick label of `axis` (drawn, from the data, of the explicit list, or its format) holds enhanced text
   !< markup, unless the labels are as they are (`noenhanced`).
   type(axis_object), intent(in) :: axis !< Axis.
   logical                       :: yes  !< Markup.
   integer(I4P)                  :: k    !< Counter.

   yes = .false.
   if (axis%tics%plain) return
   if (allocated(axis%ticks)) then
      do k = 1_I4P, size(axis%ticks, kind=I4P)
         if (allocated(axis%ticks(k)%label)) yes = yes .or. has_markup(axis%ticks(k)%label)
      enddo
   endif
   if (allocated(axis%labels)) then
      do k = 1_I4P, size(axis%labels, kind=I4P)
         if (allocated(axis%labels(k)%label)) yes = yes .or. has_markup(axis%labels(k)%label)
      enddo
   endif
   if (allocated(axis%tics%list)) then
      do k = 1_I4P, size(axis%tics%list, kind=I4P)
         if (allocated(axis%tics%list(k)%label)) yes = yes .or. has_markup(axis%tics%list(k)%label)
      enddo
   endif
   if (axis%tics%has_format()) yes = yes .or. has_markup(axis%tics%format)
   endfunction axis_markup


   pure function place_words(axis, text) result(words)
   !< The viewer tick settings `text`, after the placement of the ticks of `axis`: `axis` (on the zero axis of the other
   !< coordinate) and `rangelimited LO HI` (within the data range), if so.
   type(axis_object), intent(in) :: axis  !< Axis.
   character(len=*),  intent(in) :: text  !< Tick settings.
   character(len=:), allocatable :: words !< Settings.

   words = text
   if (limits(axis)) then
      if (len(words) > 0) words = ' '//words
      words = 'rangelimited '//real_str(axis%data_lo)//' '//real_str(axis%data_hi)//words
   endif
   if (axis%tics%on_axis) then
      if (len(words) > 0) words = ' '//words
      words = 'axis'//words
   endif
   endfunction place_words


   pure function style_words(tics, text) result(words)
   !< The viewer tick settings `text`, after the label style of `tics`: `offset X Y` (characters) and `color C`, if set.
   type(tics_object), intent(in) :: tics  !< Axis tick settings.
   character(len=*),  intent(in) :: text  !< Tick settings.
   character(len=:), allocatable :: words !< Settings.

   words = text
   if (len_trim(tics%color) > 0) then
      if (len(words) > 0) words = ' '//words
      words = 'color '//trim(tics%color)//words
   endif
   ! the font: `font SIZE BOLD ITALIC FAMILY` (0 the page's size, 1/0 flags, the family URI-encoded or `-`)
   if (tics%font%is_set()) then
      if (len(words) > 0) words = ' '//words
      words = 'font '//real_str(tics%font%size)//' '//trim(merge('1', '0', tics%font%bold))//' '// &
              trim(merge('1', '0', tics%font%italic))//' '//family_word(tics%font%family)//words
   endif
   if (any(tics%offset /= 0.0_R8P)) then
      if (len(words) > 0) words = ' '//words
      words = 'offset '//real_str(tics%offset(1))//' '//real_str(tics%offset(2))//words
   endif
   endfunction style_words


   pure function family_word(family) result(word)
   !< A font family as one word of the viewer tick settings: blanks as `%20`, `-` for none.
   character(len=*), intent(in)  :: family !< Family.
   character(len=:), allocatable :: word   !< Word.
   integer(I4P)                  :: k      !< Character counter.

   word = ''
   do k = 1_I4P, len_trim(family, kind=I4P)
      if (family(k:k) == ' ') then
         word = word//'%20'
      else
         word = word//family(k:k)
      endif
   enddo
   if (len(word) == 0) word = '-'
   endfunction family_word


   pure function plain_word(plain, tics) result(words)
   !< The viewer tick settings `tics`, after `noenhanced` if the labels are `plain` (not read as enhanced text).
   logical,          intent(in)  :: plain !< Labels as they are.
   character(len=*), intent(in)  :: tics  !< Tick settings.
   character(len=:), allocatable :: words !< Settings.

   words = tics
   if (.not. plain) return
   words = 'noenhanced'
   if (len(tics) > 0) words = words//' '//tics
   endfunction plain_word


   pure function grid_words(lines) result(words)
   !< The grid lines as the viewer reads them (`x y mx`), empty for the default x and y.
   logical, intent(in)           :: lines(6) !< x, y, x2, y2, mx, my.
   character(len=:), allocatable :: words    !< Words.
   character(len=*), parameter   :: NAMES(6) = [character(len=2) :: 'x', 'y', 'x2', 'y2', 'mx', 'my'] !< Names.
   integer(I4P)                  :: k        !< Counter.

   words = ''
   if (.not. any(lines)) return
   if (all(lines .eqv. [.true., .true., .false., .false., .false., .false.])) return
   do k = 1_I4P, 6_I4P
      if (lines(k)) words = words//' '//trim(NAMES(k))
   enddo
   words = words(2:)
   endfunction grid_words


   pure function grid_dash_array(self) result(dashes)
   !< Dash array of the grid lines: foresight's dots, or the dash type's (`set grid dt N`; 1 solid).
   class(axes_state), intent(in) :: self   !< Panel.
   character(len=:), allocatable  :: dashes !< Dash array.
   type(style_object)             :: line   !< A line of the dash type.

   dashes = GRID_DASHES
   if (self%grid_dt <= 0_I4P) return
   line%dashtype = self%grid_dt
   line%linewidth = self%grid_lw
   dashes = line%dasharray(self%dashes)
   endfunction grid_dash_array


   elemental function page_angle(self, theta) result(a)
   !< Page angle of the theta `theta` [deg] (counterclockwise from the right) [rad], after `set theta`.
   class(axes_state), intent(in) :: self  !< Panel.
   real(R8P),          intent(in) :: theta !< Theta [deg].
   real(R8P)                      :: a     !< Page angle [rad].

   a = (self%theta_origin + merge(-theta, theta, self%theta_clockwise)) * (PI_R8 / 180.0_R8P)
   endfunction page_angle


   pure function key_gnuplot(self, backend) result(yes)
   !< Whether the key is gnuplot's 2D one in the device's character cell (do_key_layout, do_key_bounds): a vector
   !< device, a 2D panel (3D and map views have gnuplot's graph3d key, text devices their rows).
   class(axes_state),    intent(in) :: self    !< Panel.
   class(backend_object), intent(in) :: backend !< Output device.
   logical                           :: yes     !< gnuplot's 2D key.

   yes = .not. (backend%row_height() > 0.0_R8P .or. self%three_d)
   endfunction key_gnuplot


   pure function key_samplen(self) result(n)
   !< The sample's length in characters, gnuplot's `samplen` (4 by default).
   class(axes_state), intent(in) :: self !< Panel.
   real(R8P)                      :: n    !< Characters.

   n = 4.0_R8P
   if (self%key_samplen >= 0.0_R8P) n = self%key_samplen
   endfunction key_samplen


   pure function key_sample_gnuplot(self, c) result(length)
   !< gnuplot's key sample: `samplen` h_char and a h_tic [px] (do_key_layout key_sample_width).
   class(axes_state), intent(in) :: self   !< Panel.
   real(R8P),          intent(in) :: c(5)   !< Character cell [px].
   real(R8P)                      :: length !< Length [px].

   length = key_samplen(self) * c(2) + c(4)
   endfunction key_sample_gnuplot


   pure function key_entry_gnuplot(self, c) result(height)
   !< gnuplot's key entry height: the larger of 1.25 v_tic and v_char, times the key `spacing` [px].
   class(axes_state), intent(in) :: self   !< Panel.
   real(R8P),          intent(in) :: c(5)   !< Character cell [px].
   real(R8P)                      :: height !< Height [px].

   height = max(1.25_R8P * c(3), c(1)) * self%key_spacing
   endfunction key_entry_gnuplot


   pure function key_sample(self, font_size) result(length)
   !< Length of a key sample [px]: `samplen` character widths (and a major tick length with `gnuplot_key`, gnuplot's
   !< `samplen * h_char + h_tic`), else 3 font sizes.
   class(axes_state), intent(in) :: self      !< Panel.
   real(R8P),          intent(in) :: font_size !< Font size [px].
   real(R8P)                      :: length    !< Length.

   length = SAMPLE_LENGTH * font_size
   if (self%key_samplen >= 0.0_R8P) then
      length = self%key_samplen * 0.6_R8P * font_size
      if (self%gnuplot_key) length = length + TICK_MAJOR
   endif
   endfunction key_sample


   pure function key_place(self) result(place)
   !< Where the key lies: `inside` the plot area, in the `left` or `right` margin, `top` (above the plot) or `bottom`
   !< (below it); outside and centred both ways it stays inside, as gnuplot. Outside, the stacking chooses the margin
   !< first (gnuplot's do_key_layout, probed on gnuplot 6.0): a vertical key goes to the side of its horizontal place
   !< (`left top`: the left margin), a horizontal key to the side of its vertical place (`left top`: above the plot),
   !< the other one when that place is centred.
   class(axes_state), intent(in) :: self  !< Panel.
   character(len=6)               :: place !< Place.

   place = 'inside'
   if (len_trim(self%key_margin) > 0) then
      place = self%key_margin
   elseif (self%key_outside) then
      if (self%key_horizontal) then
         if (trim(self%key_v) /= 'center') then
            place = self%key_v
         elseif (trim(self%key_h) /= 'center') then
            place = self%key_h
         endif
      elseif (trim(self%key_h) /= 'center') then
         place = self%key_h
      elseif (trim(self%key_v) /= 'center') then
         place = self%key_v
      endif
   endif
   endfunction key_place


   subroutine resample(self, s, x, y)
   !< The samples (`x`, `y`) of the function series `s`, and what its style derives from them: the box and step edges
   !< and the y = 0 base of boxes, impulses and histeps (sized by the samples, not by the empty series of the plot).
   class(axes_state), intent(inout) :: self !< Panel.
   integer(I4P),       intent(in)    :: s    !< Series.
   real(R8P),          intent(in)    :: x(:) !< Abscissae.
   real(R8P),          intent(in)    :: y(:) !< Ordinates.

   self%series(s)%x = x
   self%series(s)%y = y
   select case (self%series(s)%style%with)
   case (WITH_BOXES)
      call box_edges_of(x, self%boxwidth, self%boxwidth_relative, self%series(s)%xlow, self%series(s)%xhigh)
      call zero_base
   case (WITH_HISTEPS)
      call histep_edges_of(x, self%series(s)%xlow, self%series(s)%xhigh)
      call zero_base
   case (WITH_IMPULSES)
      call zero_base
   case (WITH_FILLEDCURVES)
      ! a y=V base is set by the caller, for these samples
      if (allocated(self%series(s)%ylow)) then
         if (size(self%series(s)%ylow) /= size(x)) deallocate(self%series(s)%ylow)
      endif
   endselect
   contains
      subroutine zero_base
      !< The y = 0 base, one per sample.
      if (allocated(self%series(s)%ylow)) deallocate(self%series(s)%ylow)
      allocate(self%series(s)%ylow(size(x)))
      self%series(s)%ylow = 0.0_R8P
      endsubroutine zero_base
   endsubroutine resample


   subroutine drop_last(self)
   !< Forget the last series (gnuplot's unbounded iteration ends on an empty item, not drawn).
   class(axes_state), intent(inout) :: self    !< Panel.
   type(series_object), allocatable  :: kept(:) !< Series kept.

   if (.not. allocated(self%series)) return
   if (size(self%series) == 0) return
   kept = self%series(1:size(self%series) - 1)
   call move_alloc(kept, self%series)
   endsubroutine drop_last


   function last_drawable(self) result(yes)
   !< Whether the last series has a point of finite coordinates.
   class(axes_state), intent(in) :: self !< Panel.
   logical                        :: yes  !< It has.

   yes = .false.
   if (.not. allocated(self%series)) return
   if (size(self%series) == 0) return
   associate(last => self%series(size(self%series)))
      if (allocated(last%x) .and. allocated(last%y)) yes = any(ieee_is_finite(last%x) .and. ieee_is_finite(last%y))
   endassociate
   endfunction last_drawable


   pure subroutine outline(r, r_in, a1, a2, px, py)
   !< Outline of a circle (radius `r`, from `a1` to `a2` covering 360 degrees and no hole), a wedge (from the centre
   !< along the arc from `a1` to `a2` [deg, counterclockwise]) or, with a hole of radius `r_in`, a ring sector: the
   !< vertices relative to the centre [same unit as `r`, y upward]; arcs sampled every 360/64 degrees at most.
   real(R8P),              intent(in)  :: r     !< Radius.
   real(R8P),              intent(in)  :: r_in  !< Hole radius, 0 for none.
   real(R8P),              intent(in)  :: a1    !< Start angle [deg].
   real(R8P),              intent(in)  :: a2    !< End angle [deg]; below `a1`: one more turn, as gnuplot.
   real(R8P), allocatable, intent(out) :: px(:) !< Vertex abscissae.
   real(R8P), allocatable, intent(out) :: py(:) !< Vertex ordinates.
   real(R8P), parameter                :: DEG = 4.0_R8P * atan(1.0_R8P) / 180.0_R8P !< Degrees to radians.
   real(R8P)                           :: b     !< End angle, after `a1`.
   real(R8P), allocatable              :: t(:)  !< Arc angles [rad].
   integer(I4P)                        :: m     !< Arc steps.
   integer(I4P)                        :: k     !< Counter.

   b = a2
   if (b < a1) b = b + 360.0_R8P
   if (b - a1 >= 360.0_R8P .and. r_in <= 0.0_R8P) then
      allocate(t(64))
      t = [(real(k, R8P) * 360.0_R8P / 64.0_R8P * DEG, k = 0, 63)]
      px = r * cos(t)
      py = r * sin(t)
      return
   endif
   m = max(2_I4P, ceiling((b - a1) / (360.0_R8P / 64.0_R8P), I4P))
   t = [((a1 + (b - a1) * real(k, R8P) / real(m, R8P)) * DEG, k = 0, m)]
   if (r_in > 0.0_R8P) then
      px = [r * cos(t), r_in * cos(t(m + 1:1:-1))]
      py = [r * sin(t), r_in * sin(t(m + 1:1:-1))]
   else
      px = [0.0_R8P, r * cos(t)]
      py = [0.0_R8P, r * sin(t)]
   endif
   endsubroutine outline


   pure subroutine image_range(all, zmin, zmax, found, positive)
   !< Range of the finite values (the positive ones with `positive`, for a log color axis) of the images among the
   !< series `all`, and of the `lc palette z` values. A module procedure on the series array, as `layout_histograms`:
   !< gfortran 16 debug builds misread
   !< `self%series(s)%grid` through the class dummy.
   type(series_object), intent(in)  :: all(:)   !< Series of the panel.
   real(R8P),           intent(out) :: zmin     !< Smallest value.
   real(R8P),           intent(out) :: zmax     !< Largest value.
   logical,             intent(out) :: found    !< Any finite value.
   logical,             intent(in)  :: positive !< Positive values only.
   integer(I4P)                     :: s      !< Series counter.
   integer(I4P)                     :: i      !< Column counter.
   integer(I4P)                     :: j      !< Row counter.

   zmin = huge(1.0_R8P)
   zmax = -huge(1.0_R8P)
   found = .false.
   do s = 1_I4P, size(all, kind=I4P)
      if (all(s)%palette_mode == 1_I4P .and. allocated(all(s)%zvalues)) then
         ! lc palette z: the values of the points (of pm3d quadrangles, the two lone points of their range at the end)
         do i = merge(max(1_I4P, size(all(s)%zvalues, kind=I4P) - 2_I4P), 1_I4P, all(s)%cb_lone), &
                size(all(s)%zvalues, kind=I4P)
            if (.not. ieee_is_finite(all(s)%zvalues(i))) cycle
            if (positive .and. all(s)%zvalues(i) <= 0.0_R8P) cycle
            found = .true.
            zmin = min(zmin, all(s)%zvalues(i))
            zmax = max(zmax, all(s)%zvalues(i))
         enddo
      endif
      if (all(s)%style%with /= WITH_IMAGE .or. allocated(all(s)%channels)) cycle
      do j = 1_I4P, size(all(s)%grid, 2, kind=I4P)
         do i = 1_I4P, size(all(s)%grid, 1, kind=I4P)
            if (.not. ieee_is_finite(all(s)%grid(i, j))) cycle
            if (positive .and. all(s)%grid(i, j) <= 0.0_R8P) cycle
            found = .true.
            zmin = min(zmin, all(s)%grid(i, j))
            zmax = max(zmax, all(s)%grid(i, j))
         enddo
      enddo
   enddo
   endsubroutine image_range


   pure subroutine polar_extent(all, rmax, found)
   !< Largest |r| of the points of the series `all` (theta:r) drawn on a polar panel, readouts aside.
   type(series_object), intent(in)  :: all(:) !< Series, theta:r.
   real(R8P),           intent(out) :: rmax   !< Largest |r|.
   logical,             intent(out) :: found  !< Any point.
   integer(I4P)                     :: s      !< Series counter.
   integer(I4P)                     :: i      !< Point counter.

   rmax = 0.0_R8P
   found = .false.
   do s = 1_I4P, size(all, kind=I4P)
      if (all(s)%style%with == WITH_READOUT) cycle
      do i = 1_I4P, size(all(s)%x, kind=I4P)
         if (.not. (ieee_is_finite(all(s)%x(i)) .and. ieee_is_finite(all(s)%y(i)))) cycle
         rmax = max(rmax, abs(all(s)%y(i)))
         found = .true.
         ! the tips of vectors
         if (all(s)%style%with == WITH_VECTORS .and. allocated(all(s)%tips)) then
            if (i <= size(all(s)%tips, 2)) then
               if (ieee_is_finite(all(s)%tips(2, i))) rmax = max(rmax, abs(all(s)%tips(2, i)))
            endif
         endif
         ! the radial error bars
         if (all(s)%style%with == WITH_YERRORBARS .and. allocated(all(s)%yhigh)) then
            if (i <= size(all(s)%yhigh)) then
               if (ieee_is_finite(all(s)%yhigh(i))) rmax = max(rmax, abs(all(s)%yhigh(i)))
            endif
         endif
      enddo
   enddo
   endsubroutine polar_extent


   subroutine polar_bands(all)
   !< The filled curves with a base (`filledcurves [above|below] r=V`, the base in `ylow`) of the series `all`
   !< (theta:r) made closed polygons of theta:r, apart at undefined points: each piece of the band between the curve
   !< and the circle r = V (only where the curve is above it, or below, with `above`, `below`), the curve forward and
   !< the circle back, the crossings interpolated in theta, as gnuplot's polar filledcurves.
   type(series_object), intent(inout) :: all(:)  !< Series, theta:r.
   real(R8P), allocatable             :: px(:)   !< Polygon thetas.
   real(R8P), allocatable             :: py(:)   !< Polygon radii.
   real(R8P), allocatable             :: bx(:)   !< Polygon thetas of the circle, back.
   real(R8P), allocatable             :: by(:)   !< Polygon radii of the circle, back.
   real(R8P)                          :: nan     !< Undefined value.
   real(R8P)                          :: f       !< Crossing fraction.
   real(R8P)                          :: tc      !< Crossing theta.
   integer(I4P)                       :: s       !< Series counter.
   integer(I4P)                       :: i       !< Point counter.
   integer(I4P)                       :: k       !< Reverse cursor.
   integer(I4P)                       :: n       !< Points.
   integer(I4P)                       :: np      !< Polygon points written.
   integer(I4P)                       :: nb      !< Circle-back points buffered.
   logical                            :: inside  !< The current point in the band.
   logical                            :: was     !< The previous point in the band.
   logical                            :: open_   !< A polygon in progress.

   nan = ieee_value(1.0_R8P, ieee_quiet_nan)
   do s = 1_I4P, size(all, kind=I4P)
      if (all(s)%style%with /= WITH_FILLEDCURVES .or. .not. allocated(all(s)%ylow)) cycle
      n = size(all(s)%x, kind=I4P)
      allocate(px(4_I4P * n + 2_I4P), py(4_I4P * n + 2_I4P), bx(n), by(n))
      np = 0_I4P
      nb = 0_I4P
      open_ = .false.
      was = .false.
      do i = 1_I4P, n
         inside = ieee_is_finite(all(s)%x(i)) .and. ieee_is_finite(all(s)%y(i)) .and. ieee_is_finite(all(s)%ylow(i))
         if (inside .and. all(s)%curve_side > 0_I4P) inside = all(s)%y(i) >= all(s)%ylow(i)
         if (inside .and. all(s)%curve_side < 0_I4P) inside = all(s)%y(i) <= all(s)%ylow(i)
         if (i > 1_I4P .and. all(s)%curve_side /= 0_I4P .and. (inside .neqv. was)) then
            ! the curve crosses the circle between the points: the piece starts or ends there
            if (ieee_is_finite(all(s)%y(i - 1_I4P)) .and. ieee_is_finite(all(s)%y(i))) then
               f = (all(s)%ylow(i - 1_I4P) - all(s)%y(i - 1_I4P)) / &
                   ((all(s)%y(i) - all(s)%y(i - 1_I4P)) - (all(s)%ylow(i) - all(s)%ylow(i - 1_I4P)))
               tc = all(s)%x(i - 1_I4P) + f * (all(s)%x(i) - all(s)%x(i - 1_I4P))
               np = np + 1_I4P
               px(np) = tc
               py(np) = all(s)%ylow(i - 1_I4P) + f * (all(s)%ylow(i) - all(s)%ylow(i - 1_I4P))
               if (.not. inside) call close_piece
            elseif (.not. inside) then
               call close_piece
            endif
         elseif (.not. inside .and. open_) then
            call close_piece
         endif
         if (inside) then
            np = np + 1_I4P
            px(np) = all(s)%x(i)
            py(np) = all(s)%y(i)
            nb = nb + 1_I4P
            bx(nb) = all(s)%x(i)
            by(nb) = all(s)%ylow(i)
            open_ = .true.
         endif
         was = inside
      enddo
      if (open_) call close_piece
      all(s)%x = px(1:np)
      all(s)%y = py(1:np)
      deallocate(all(s)%ylow)
      all(s)%curve_side = 0_I4P
      all(s)%curve_to = 0_I4P
      deallocate(px, py, bx, by)
   enddo
   contains
      subroutine close_piece
      !< The piece in progress closed: the circle back to its start, then a gap.

      if (np > 0_I4P) then
         do k = nb, 1_I4P, -1_I4P
            np = np + 1_I4P
            px(np) = bx(k)
            py(np) = by(k)
         enddo
         np = np + 1_I4P
         px(np) = nan
         py(np) = nan
      endif
      nb = 0_I4P
      open_ = .false.
      endsubroutine close_piece
   endsubroutine polar_bands


   pure subroutine polar_positive_min(all, rmin)
   !< Smallest positive r of the points of the series `all` (theta:r), readouts aside; 0 if none.
   type(series_object), intent(in)  :: all(:) !< Series, theta:r.
   real(R8P),           intent(out) :: rmin   !< Smallest positive r.
   integer(I4P)                     :: s      !< Series counter.
   integer(I4P)                     :: i      !< Point counter.

   rmin = huge(1.0_R8P)
   do s = 1_I4P, size(all, kind=I4P)
      if (all(s)%style%with == WITH_READOUT) cycle
      do i = 1_I4P, size(all(s)%x, kind=I4P)
         if (.not. (ieee_is_finite(all(s)%x(i)) .and. ieee_is_finite(all(s)%y(i)))) cycle
         if (all(s)%y(i) > 0.0_R8P) rmin = min(rmin, all(s)%y(i))
      enddo
   enddo
   if (rmin == huge(1.0_R8P)) rmin = 0.0_R8P
   endsubroutine polar_positive_min


   pure function polar_rho(raxis, r) result(rho)
   !< Distance from the pole of the radius `r` on the r axis `raxis` [r units]: r - rmin, or log10(r / rmin) on a log
   !< axis (`set logscale r`).
   type(axis_object), intent(in) :: raxis !< Radial axis.
   real(R8P),         intent(in) :: r     !< Radius.
   real(R8P)                     :: rho   !< Distance.

   if (raxis%log) then
      rho = -huge(1.0_R8P)
      if (r > 0.0_R8P .and. raxis%lo > 0.0_R8P) rho = log10(r / raxis%lo)
   elseif (raxis%hi < raxis%lo) then
      ! a reversed r axis (gnuplot `set rrange [90:0]`): its start at the pole, r growing towards it
      rho = raxis%lo - r
   else
      rho = r - raxis%lo
   endif
   endfunction polar_rho


   pure subroutine polar_window(all, fixed, ends)
   !< Make undefined the points of the series `all` (theta:r) whose theta lies outside the fixed ends of the theta range
   !< (gnuplot `set trange`, which excludes them from polar data plots); an autoscaled end excludes nothing. Readouts
   !< kept. A module procedure on the series array, as `polar_project`.
   type(series_object), intent(inout) :: all(:)   !< Series, theta:r.
   logical,             intent(in)    :: fixed(:) !< Start, end of the theta range set.
   real(R8P),           intent(in)    :: ends(:)  !< Start, end of the theta range.
   real(R8P)                          :: lo       !< Smallest theta kept.
   real(R8P)                          :: hi       !< Largest theta kept.
   integer(I4P)                       :: s        !< Series counter.
   integer(I4P)                       :: i        !< Point counter.

   if (.not. any(fixed)) return
   lo = -huge(1.0_R8P)
   hi = huge(1.0_R8P)
   if (fixed(1)) lo = ends(1)
   if (fixed(2)) hi = ends(2)
   if (fixed(1) .and. fixed(2) .and. ends(1) > ends(2)) then
      lo = ends(2)
      hi = ends(1)
   endif
   do s = 1_I4P, size(all, kind=I4P)
      if (all(s)%style%with == WITH_READOUT) cycle
      do i = 1_I4P, size(all(s)%x, kind=I4P)
         if (.not. ieee_is_finite(all(s)%x(i))) cycle
         if (all(s)%x(i) < lo .or. all(s)%x(i) > hi) all(s)%y(i) = ieee_value(1.0_R8P, ieee_quiet_nan)
      enddo
   enddo
   endsubroutine polar_window


   pure subroutine polar_project(all, rmin, cut, degrees, origin, clockwise, logr, reversed, rim)
   !< Project the series `all` from theta:r to x:y about the pole at r = `rmin`, as gnuplot: x = (r - rmin) cos(phi),
   !< y = (r - rmin) sin(phi), phi the page angle of theta (`logr`: log10(r / rmin) for r - rmin); with `cut` (a fixed
   !< `rmin`) a point with r below `rmin` is undefined, else it lies across the pole. Readouts kept. A point beyond the
   !< end of the r range (farther than `rim` from the pole) is undefined, as gnuplot clips it; on lines one next to a
   !< point within moves to where their segment crosses the rim (gnuplot's clipped segment, the curve's end).
   !< (A module procedure, not a binding: gfortran 16 debug builds misread the components of `self%series` reached
   !< through the class dummy after their reallocation.)
   type(series_object), intent(inout) :: all(:)    !< Series: theta:r in, x:y out.
   real(R8P),           intent(in)    :: rmin      !< r at the pole.
   logical,             intent(in)    :: cut       !< Points below `rmin` undefined.
   logical,             intent(in)    :: degrees   !< Theta in degrees, else radians.
   real(R8P),           intent(in)    :: origin    !< Page angle of theta = 0 [deg].
   logical,             intent(in)    :: clockwise !< Theta grows clockwise.
   logical,             intent(in)    :: logr      !< Log r axis.
   logical,             intent(in)    :: reversed  !< A reversed r axis: r = `rmin` at the pole, smaller r outwards;
                                                   !< a larger r undefined.
   real(R8P),           intent(in)    :: rim       !< Distance of the r range end from the pole [r units].
   real(R8P),           allocatable   :: px(:)     !< Abscissae, unclipped.
   real(R8P),           allocatable   :: py(:)     !< Ordinates, unclipped.
   logical,             allocatable   :: out(:)    !< Beyond the rim.
   integer(I4P)                       :: j         !< Neighbour within the rim.
   real(R8P)                          :: nan       !< Undefined value.
   real(R8P)                          :: phi       !< Page angle [rad].
   real(R8P)                          :: rho       !< Distance from the pole [r units].
   real(R8P)                          :: r         !< An error bar end [r units].
   integer(I4P)                       :: s         !< Series counter.
   integer(I4P)                       :: i         !< Point counter.

   nan = ieee_value(1.0_R8P, ieee_quiet_nan)
   do s = 1_I4P, size(all, kind=I4P)
      if (all(s)%style%with == WITH_READOUT) cycle
      if (all(s)%style%with == WITH_YERRORBARS .and. allocated(all(s)%ylow) .and. allocated(all(s)%yhigh)) then
         ! the radial error bars: the ends at r low and r high, as x:y in xlow:ylow and xhigh:yhigh
         if (allocated(all(s)%xlow)) deallocate(all(s)%xlow)
         if (allocated(all(s)%xhigh)) deallocate(all(s)%xhigh)
         allocate(all(s)%xlow(size(all(s)%x)), all(s)%xhigh(size(all(s)%x)))
         do i = 1_I4P, size(all(s)%x, kind=I4P)
            r = all(s)%ylow(i)
            call project(all(s)%x(i), r, all(s)%xlow(i), all(s)%ylow(i))
            r = all(s)%yhigh(i)
            call project(all(s)%x(i), r, all(s)%xhigh(i), all(s)%yhigh(i))
         enddo
         all(s)%radial_bars = .true.
      endif
      ! vectors: the tips (theta + dtheta, r + dr) too, as gnuplot's polar vectors
      if (all(s)%style%with == WITH_VECTORS .and. allocated(all(s)%tips)) then
         do i = 1_I4P, min(size(all(s)%x), size(all(s)%tips, 2))
            phi = all(s)%tips(1, i)
            r = all(s)%tips(2, i)
            call project(phi, r, all(s)%tips(1, i), all(s)%tips(2, i))
         enddo
      endif
      do i = 1_I4P, size(all(s)%x, kind=I4P)
         phi = all(s)%x(i)
         r = all(s)%y(i)
         call project(phi, r, all(s)%x(i), all(s)%y(i))
      enddo
      ! beyond the rim: undefined, or on lines moved to the crossing of the rim
      if (.not. (rim > 0.0_R8P)) cycle
      px = all(s)%x
      py = all(s)%y
      allocate(out(size(px)))
      out = .false.
      do i = 1_I4P, size(px, kind=I4P)
         if (ieee_is_finite(px(i)) .and. ieee_is_finite(py(i))) out(i) = hypot(px(i), py(i)) > rim * (1.0_R8P + 1.0e-9_R8P)
      enddo
      do i = 1_I4P, size(px, kind=I4P)
         if (.not. out(i)) cycle
         all(s)%x(i) = nan
         all(s)%y(i) = nan
         if (all(s)%style%with /= WITH_LINES) cycle
         ! the neighbour within the rim, before then after (defined and not out)
         j = 0_I4P
         if (i > 1_I4P) then
            if (ieee_is_finite(px(i - 1_I4P)) .and. ieee_is_finite(py(i - 1_I4P))) then
               if (.not. out(i - 1_I4P)) j = i - 1_I4P
            endif
         endif
         if (j == 0_I4P .and. i < size(px, kind=I4P)) then
            if (ieee_is_finite(px(i + 1_I4P)) .and. ieee_is_finite(py(i + 1_I4P))) then
               if (.not. out(i + 1_I4P)) j = i + 1_I4P
            endif
         endif
         if (j > 0_I4P) call crossing(px(j), py(j), px(i), py(i), all(s)%x(i), all(s)%y(i))
      enddo
      deallocate(out)
   enddo
   contains
      pure subroutine crossing(ax, ay, bx, by, cx, cy)
      !< Where the segment from (ax, ay), within the rim, to (bx, by), beyond it, crosses the rim.
      real(R8P), intent(in)  :: ax, ay !< Point within.
      real(R8P), intent(in)  :: bx, by !< Point beyond.
      real(R8P), intent(out) :: cx, cy !< Crossing.
      real(R8P)              :: dx, dy !< Segment.
      real(R8P)              :: qa, qb, qc !< Quadratic coefficients of |a + t d| = rim.
      real(R8P)              :: t      !< Segment fraction.

      dx = bx - ax
      dy = by - ay
      qa = dx * dx + dy * dy
      qb = 2.0_R8P * (ax * dx + ay * dy)
      qc = ax * ax + ay * ay - rim * rim
      t = 1.0_R8P
      if (qa > 0.0_R8P) t = (-qb + sqrt(max(qb * qb - 4.0_R8P * qa * qc, 0.0_R8P))) / (2.0_R8P * qa)
      t = min(max(t, 0.0_R8P), 1.0_R8P)
      cx = ax + t * dx
      cy = ay + t * dy
      endsubroutine crossing

      pure subroutine project(theta, r, px, py)
      !< x:y of theta:r, as the points (undefined below a cut pole).
      real(R8P), intent(in)  :: theta !< Theta.
      real(R8P), intent(in)  :: r     !< Radius.
      real(R8P), intent(out) :: px    !< Abscissa.
      real(R8P), intent(out) :: py    !< Ordinate.
      real(R8P)              :: a     !< Page angle [rad].
      real(R8P)              :: d     !< Distance from the pole.

      px = nan
      py = nan
      if (.not. (ieee_is_finite(theta) .and. ieee_is_finite(r))) return
      a = theta
      if (degrees) a = a * (PI_R8 / 180.0_R8P)
      if (clockwise) a = -a
      a = a + origin * (PI_R8 / 180.0_R8P)
      if (logr) then
         if (.not. (r > 0.0_R8P .and. r >= rmin)) return
         d = log10(r / rmin)
      elseif (reversed) then
         if (r > rmin) return
         d = rmin - r
      elseif (.not. cut .or. r >= rmin) then
         d = r - rmin
      elseif (rmin >= 0.0_R8P .and. r < -rmin) then
         ! a fixed start: a negative r beyond -rmin across the pole, at |r| - rmin, as gnuplot's polar_to_xy
         d = r + rmin
      else
         return
      endif
      px = d * cos(a)
      py = d * sin(a)
      endsubroutine project
   endsubroutine polar_project


   pure subroutine boxplot_words(words, style, bad)
   !< Update the boxplot `style` with gnuplot `set style boxplot` words: `range R`, `fraction F`, `[no]outliers`,
   !< `pointtype|pt P`, `candlesticks`, `financebars`, `medianlinewidth W`, `separation S`, `labels off|auto|x`,
   !< `sorted`, `unsorted`. `bad` names the first problem, empty if none (the style is then unchanged).
   character(len=*),              intent(in)    :: words !< Words.
   type(boxplot_style),           intent(inout) :: style !< Boxplot style.
   character(len=:), allocatable, intent(out)   :: bad   !< Problem, empty if none.
   type(boxplot_style)                          :: new   !< Updated style.
   character(len=:), allocatable                :: w     !< Current word.
   character(len=:), allocatable                :: arg   !< Its argument.
   real(R8P)                                    :: r     !< Numeric argument.
   integer(I4P)                                 :: pos   !< Scan position.
   integer(I4P)                                 :: ios   !< Read status.

   bad = ''
   new = style
   pos = 1_I4P
   do
      call next_word(pos, w)
      if (len(w) == 0) exit
      select case (w)
      case ('outliers', 'nooutliers')
         new%outliers = w == 'outliers'
      case ('candlesticks', 'financebars')
         new%financebars = w == 'financebars'
      case ('sorted', 'unsorted')
         new%sorted = w == 'sorted'
      case ('labels')
         call next_word(pos, arg)
         select case (arg)
         case ('off', 'auto', 'x')
            new%labels = arg
         case default
            bad = 'labels off, auto or x expected'
            return
         endselect
      case ('range', 'fraction', 'pointtype', 'pt', 'medianlinewidth', 'separation')
         call next_word(pos, arg)
         read(arg, *, iostat=ios) r
         if (len(arg) == 0 .or. ios /= 0) then
            bad = w//' needs a number'
            return
         endif
         select case (w)
         case ('range')
            if (r < 0.0_R8P) then
               bad = 'the range must not be negative'
               return
            endif
            new%range = r
            new%fraction = 0.0_R8P
         case ('fraction')
            if (r <= 0.0_R8P .or. r > 1.0_R8P) then
               bad = 'the fraction is above 0 and up to 1'
               return
            endif
            new%fraction = r
         case ('pointtype', 'pt')
            if (r < 0.0_R8P .or. r /= aint(r)) then
               bad = 'the point type is an integer >= 0'
               return
            endif
            new%pointtype = int(r, I4P)
         case ('medianlinewidth')
            if (r < 0.0_R8P) then
               bad = 'the median line width must not be negative'
               return
            endif
            new%median_width = r
         case default
            if (.not. r > 0.0_R8P) then
               bad = 'the separation must be positive'
               return
            endif
            new%separation = r
         endselect
      case default
         bad = 'unsupported option "'//w//'"'
         return
      endselect
   enddo
   style = new
   contains
      pure subroutine next_word(pos, word)
      !< Next blank separated word of `words` from `pos` (advanced past it), empty at the end.
      integer(I4P),                  intent(inout) :: pos   !< Scan position.
      character(len=:), allocatable, intent(out)   :: word  !< Word.
      integer(I4P)                                 :: first !< Word start.

      do while (pos <= len(words))
         if (words(pos:pos) /= ' ') exit
         pos = pos + 1_I4P
      enddo
      first = pos
      do while (pos <= len(words))
         if (words(pos:pos) == ' ') exit
         pos = pos + 1_I4P
      enddo
      word = words(first:pos - 1_I4P)
      endsubroutine next_word
   endsubroutine boxplot_words


   pure subroutine curve_words(words, series, bad)
   !< Filled curve options of `series` from gnuplot words: `closed`, `x1` (to the bottom), `x2` (to the top), `xy=X,Y`
   !< (to a point), `y1` or `y` (to the left border), `y2` (to the right one), `x1=V`, `x2=V`, `x=V` (to the vertical
   !< line x = V, as gnuplot 6.0 draws them), `above`, `below` (where the curve is above or below its line or second
   !< curve). `bad` names the first problem.
   character(len=*),              intent(in)    :: words  !< Words.
   type(series_object),           intent(inout) :: series !< Filled curve series.
   character(len=:), allocatable, intent(out)   :: bad    !< Problem, empty if none.
   character(len=:), allocatable                :: w      !< Current word.
   integer(I4P)                                 :: pos    !< Scan position.
   integer(I4P)                                 :: comma  !< Comma position.
   integer(I4P)                                 :: ios    !< Read status.

   bad = ''
   pos = 1_I4P
   do
      call scan_word(words, pos, w)
      if (len(w) == 0) exit
      select case (w)
      case ('closed')
         series%curve_to = 0_I4P
      case ('x1')
         series%curve_to = 1_I4P
      case ('x2')
         series%curve_to = 2_I4P
      case ('y1', 'y')
         series%curve_to = 4_I4P
      case ('y2')
         series%curve_to = 5_I4P
      case ('above')
         series%curve_side = 1_I4P
      case ('below')
         series%curve_side = -1_I4P
      case default
         if (index(w, 'x1=') == 1 .or. index(w, 'x2=') == 1 .or. index(w, 'x=') == 1) then
            read(w(index(w, '=') + 1:), *, iostat=ios) series%curve_point(1)
            if (ios /= 0) then
               bad = 'x=V expected, found "'//w//'"'
               return
            endif
            series%curve_to = 6_I4P
            cycle
         endif
         if (index(w, 'xy=') /= 1) then
            bad = 'option "'//w//'" is not supported (closed, x1, x2, y1, y2, x=V, xy=X,Y, above, below)'
            return
         endif
         comma = index(w, ',', kind=I4P)
         ios = 1
         if (comma > 4_I4P) then
            read(w(4:comma - 1_I4P), *, iostat=ios) series%curve_point(1)
            if (ios == 0) read(w(comma + 1_I4P:), *, iostat=ios) series%curve_point(2)
         endif
         if (ios /= 0) then
            bad = 'xy=X,Y expected, found "'//w//'"'
            return
         endif
         series%curve_to = 3_I4P
      endselect
   enddo
   endsubroutine curve_words


   subroutine spider_words(words, style, bad)
   !< The spider plot `style` from gnuplot `set style spiderplot` words: fill style words (after an optional `fs` or
   !< `fillstyle`), `lw|linewidth W`, `pt|pointtype N`, `ps|pointsize S`. `bad` names the first problem.
   character(len=*),              intent(in)    :: words !< Words.
   type(style_object),            intent(inout) :: style !< Spider plot style.
   character(len=:), allocatable, intent(out)   :: bad   !< Problem, empty if none.
   character(len=:), allocatable                :: w     !< Current word.
   character(len=:), allocatable                :: arg   !< Argument.
   character(len=:), allocatable                :: fill  !< Fill words.
   type(style_object)                           :: new   !< Updated style.
   real(R8P)                                    :: r     !< Number.
   integer(I4P)                                 :: pos   !< Scan position.
   integer(I4P)                                 :: ios   !< Read status.

   bad = ''
   new = style
   fill = ''
   pos = 1_I4P
   do
      call scan_word(words, pos, w)
      if (len(w) == 0) exit
      select case (w)
      case ('fs', 'fillstyle')
      case ('lw', 'linewidth', 'pt', 'pointtype', 'ps', 'pointsize')
         call scan_word(words, pos, arg)
         read(arg, *, iostat=ios) r
         if (len(arg) == 0 .or. ios /= 0) then
            bad = w//' needs a number'
            return
         endif
         select case (w)
         case ('lw', 'linewidth')
            new%linewidth = r
         case ('pt', 'pointtype')
            new%pointtype = int(r, I4P)
         case default
            new%pointsize = r
         endselect
      case default
         fill = fill//' '//w
      endselect
   enddo
   if (len(fill) > 0) then
      call fill_style(fill, new, bad)
      if (len(bad) > 0) then
         bad = 'unsupported option "'//bad//'"'
         return
      endif
   endif
   style = new
   endsubroutine spider_words


   pure subroutine head_words(words, head, filled, bad)
   !< Arrowheads from gnuplot words: `head` (at the end), `heads` (both), `nohead`, `backhead` (at the start); `filled`,
   !< `empty` or `nofilled` (open). `bad` names an unknown word, empty if none.
   character(len=*),              intent(in)    :: words  !< Words.
   integer(I4P),                  intent(inout) :: head   !< Heads: 0 none, 1 end, 2 start, 3 both.
   logical,                       intent(inout) :: filled !< Filled heads.
   character(len=:), allocatable, intent(out)   :: bad    !< Unknown word, empty if none.
   character(len=:), allocatable                :: w      !< Current word.
   integer(I4P)                                 :: pos    !< Scan position.

   bad = ''
   pos = 1_I4P
   do
      call scan_word(words, pos, w)
      if (len(w) == 0) exit
      select case (w)
      case ('head')
         head = 1_I4P
      case ('heads')
         head = 3_I4P
      case ('nohead')
         head = 0_I4P
      case ('backhead')
         head = 2_I4P
      case ('filled')
         filled = .true.
      case ('empty', 'nofilled')
         filled = .false.
      case default
         bad = 'unsupported arrow option "'//w//'" (head, heads, nohead, backhead, filled, empty, nofilled)'
         return
      endselect
   enddo
   endsubroutine head_words


   pure subroutine label_words(words, series, bad)
   !< Label options of `series` from gnuplot `with labels` words: `left`, `center`, `right`, `rotate by A`, `norotate`,
   !< `offset X,Y` [characters], `point` / `nopoint`, `tc|textcolor [rgb] "color"`. `bad` names the first problem.
   character(len=*),              intent(in)    :: words  !< Words.
   type(series_object),           intent(inout) :: series !< Labels series.
   character(len=:), allocatable, intent(out)   :: bad    !< Problem, empty if none.
   character(len=:), allocatable                :: w      !< Current word.
   character(len=:), allocatable                :: arg    !< Argument.
   real(R8P)                                    :: r(2)   !< Numbers.
   integer(I4P)                                 :: pos    !< Scan position.
   integer(I4P)                                 :: comma  !< Comma position.
   integer(I4P)                                 :: ios    !< Read status.

   bad = ''
   pos = 1_I4P
   do
      call scan_word(words, pos, w)
      if (len(w) == 0) exit
      select case (w)
      case ('left')
         series%text_anchor = 'start'
      case ('center', 'centre')
         series%text_anchor = 'middle'
      case ('right')
         series%text_anchor = 'end'
      case ('norotate')
         series%text_rotate = 0.0_R8P
      case ('rotate')
         call scan_word(words, pos, arg)
         if (arg /= 'by') then
            bad = 'rotate by A expected'
            return
         endif
         call scan_word(words, pos, arg)
         read(arg, *, iostat=ios) r(1)
         if (len(arg) == 0 .or. ios /= 0) then
            bad = 'rotate by A expected'
            return
         endif
         series%text_rotate = r(1)
      case ('offset')
         call scan_word(words, pos, arg)
         comma = index(arg, ',', kind=I4P)
         ios = 1
         if (comma > 1_I4P) then
            read(arg(1:comma - 1_I4P), *, iostat=ios) r(1)
            if (ios == 0) read(arg(comma + 1_I4P:), *, iostat=ios) r(2)
         endif
         if (ios /= 0) then
            bad = 'offset X,Y expected'
            return
         endif
         series%text_offset = r
      case ('point')
         series%text_point = .true.
      case ('nopoint')
         series%text_point = .false.
      case ('boxed')
         series%text_boxed = .true.
      case ('tc', 'textcolor')
         call scan_word(words, pos, arg)
         if (arg == 'rgb') call scan_word(words, pos, arg)
         if (len(arg) < 3) then
            bad = 'tc "color" expected'
            return
         endif
         if (.not. ((arg(1:1) == '"' .and. arg(len(arg):) == '"') .or. (arg(1:1) == "'" .and. arg(len(arg):) == "'"))) &
            then
            bad = 'tc "color" expected'
            return
         endif
         series%text_color = arg(2:len(arg) - 1)
      case default
         bad = 'unsupported option "'//w//'"'
         return
      endselect
   enddo
   endsubroutine label_words


   pure subroutine scan_word(text, pos, word)
   !< Next blank separated word of `text` from `pos`, advanced past it; a quoted word may hold blanks. Empty at the end.
   character(len=*),              intent(in)    :: text !< Text.
   integer(I4P),                  intent(inout) :: pos  !< Scan position.
   character(len=:), allocatable, intent(out)   :: word !< Word.
   integer(I4P)                                 :: first !< Word start.
   character(len=1)                             :: q     !< Open quote.

   do while (pos <= len(text))
      if (text(pos:pos) /= ' ') exit
      pos = pos + 1_I4P
   enddo
   first = pos
   if (pos <= len(text)) then
      if (text(pos:pos) == '"' .or. text(pos:pos) == "'") then
         q = text(pos:pos)
         pos = pos + 1_I4P
         do while (pos <= len(text))
            if (text(pos:pos) == q) exit
            pos = pos + 1_I4P
         enddo
         pos = min(pos + 1_I4P, len(text) + 1_I4P)
         word = text(first:pos - 1_I4P)
         return
      endif
   endif
   do while (pos <= len(text))
      if (text(pos:pos) == ' ') exit
      pos = pos + 1_I4P
   enddo
   word = text(first:pos - 1_I4P)
   endsubroutine scan_word


   elemental function polar_series(series) result(ok)
   !< Whether `series` can be drawn on a polar panel (see POLAR_STYLES).
   type(series_object), intent(in) :: series !< Series.
   logical                         :: ok     !< Polar series.

   select case (series%style%with)
   case (WITH_LINES, WITH_POINTS, WITH_LINESPOINTS, WITH_READOUT, WITH_SECTORS, WITH_IMPULSES, WITH_YERRORBARS, &
         WITH_LABELS, WITH_POLYGONS, WITH_VECTORS)
      ! yerrorbars: radial bars, r low to r high at theta (gnuplot's polar error bars); vectors: from theta:r to
      ! theta+dtheta:r+dr
      ok = .true.
   case (WITH_FILLEDCURVES)
      ! a base (ylow) is the circle of `r=V`
      ok = .true.
   case default
      ok = .false.
   endselect
   ok = ok .and. .not. (series%y2 .or. series%x2)
   endfunction polar_series


   elemental function is_panel_chart(with) result(is)
   !< Whether the style `with` is a chart alone in its panel, without the x and y axes: pie, gauge, radar, rose, and the
   !< parallel axis and spider plots.
   integer(I4P), intent(in) :: with !< Style code.
   logical                  :: is   !< Panel chart.

   is = any(with == [WITH_PIE, WITH_GAUGE, WITH_RADAR, WITH_ROSE, WITH_PARALLELAXES, WITH_SPIDERPLOT])
   endfunction is_panel_chart


   pure function has_image(self, palette) result(has)
   !< Whether the panel has an image; with `palette` true, an image of values colored by the palette (not RGB) or a
   !< series colored by it (`lc palette`): the color axis and its box are then drawn.
   class(axes_state), intent(in)           :: self    !< Panel.
   logical,            intent(in), optional :: palette !< Palette images only.
   logical                                  :: has     !< An image is plotted.
   logical                                  :: only    !< Palette images only.

   has = .false.
   only = .false.
   if (present(palette)) only = palette
   if (.not. allocated(self%series)) return
   has = any_image(self%series, only)
   endfunction has_image


   pure function any_image(all, palette) result(has)
   !< Whether the series `all` hold an image, a palette one (not RGB) if `palette`. A module procedure on the series
   !< array, as `image_range`: gfortran 16 debug builds misread the components of `self%series(s)` through the class
   !< dummy.
   type(series_object), intent(in) :: all(:)  !< Series of the panel.
   logical,             intent(in) :: palette !< Palette images only.
   logical                         :: has     !< An image is plotted.
   integer(I4P)                    :: s       !< Series counter.

   has = .false.
   do s = 1_I4P, size(all, kind=I4P)
      ! a series colored by the palette (lc palette) needs the color axis and its box, as a palette image
      if (palette .and. all(s)%palette_mode > 0_I4P) has = .true.
      if (all(s)%style%with /= WITH_IMAGE) cycle
      if (palette .and. allocated(all(s)%channels)) cycle
      has = .true.
   enddo
   endfunction any_image


   pure subroutine paint_series(all, p, cbaxis, maps)
   !< The colors of the series of `all` colored by the palette `p` (gnuplot `lc palette`): per point over the color
   !< axis `cbaxis` (`z`; the key line sample takes the first point's color, the point sample the last's), one color
   !< axis value (`cb`) or one fraction
   !< (`frac`). A value not placeable on a log color axis takes its low end, as the images. A module procedure on the
   !< series array, as `image_range`.
   type(series_object),  intent(inout) :: all(:) !< Series of the panel.
   type(palette_object), intent(in)    :: p      !< Effective palette.
   type(axis_object),    intent(in)    :: cbaxis !< Color axis.
   type(colormap_object), intent(in), optional :: maps(:) !< Named colormaps (a series' `colormap`).
   integer(I4P)                        :: s      !< Series counter.
   integer(I4P)                        :: i      !< Point counter.

   do s = 1_I4P, size(all, kind=I4P)
      select case (all(s)%palette_mode)
      case (1_I4P)
         if (.not. allocated(all(s)%zvalues)) cycle
         if (all(s)%colormap > 0_I4P .and. present(maps)) then
            ! a named colormap (gnuplot `lc palette NAME`): its colors, over its range if set
            if (all(s)%colormap <= size(maps)) then
               if (allocated(all(s)%colors)) deallocate(all(s)%colors)
               allocate(all(s)%colors(size(all(s)%zvalues)))
               do i = 1_I4P, size(all(s)%zvalues, kind=I4P)
                  all(s)%colors(i) = map_color(maps(all(s)%colormap), all(s)%zvalues(i))
               enddo
               if (size(all(s)%colors) > 0) all(s)%style%color = all(s)%colors(1)
               cycle
            endif
         endif
         if (allocated(all(s)%arrow_heads) .or. all(s)%colors_kept) then
            ! arrowstyle variable: only the arrows of a palette style (a z value) take a palette color; colors kept
            ! (pm3d lc rgb variable): only the lone points of the color range
            do i = 1_I4P, min(size(all(s)%zvalues, kind=I4P), size(all(s)%colors, kind=I4P))
               if (ieee_is_finite(all(s)%zvalues(i))) all(s)%colors(i) = cb_color(all(s)%zvalues(i))
            enddo
            cycle
         endif
         if (allocated(all(s)%colors)) deallocate(all(s)%colors)
         allocate(all(s)%colors(size(all(s)%zvalues)))
         do i = 1_I4P, size(all(s)%zvalues, kind=I4P)
            all(s)%colors(i) = cb_color(all(s)%zvalues(i))
         enddo
         if (size(all(s)%colors) > 0) all(s)%style%color = all(s)%colors(1)
         ! a polar gridded surface: the key sample in the middle of the palette, as gnuplot
         if (all(s)%key_mid_palette) all(s)%style%color = hex_color(p%rgb(0.5_R8P))
      case (2_I4P)
         all(s)%style%color = cb_color(all(s)%palette_value)
      case (3_I4P)
         all(s)%style%color = hex_color(p%rgb(all(s)%palette_value))
      endselect
   enddo
   contains
      pure function cb_color(value) result(hex)
      !< Color of the color axis `value`.
      real(R8P), intent(in) :: value !< Value.
      character(len=7)      :: hex   !< Color.

      if (ieee_is_nan(value)) then
         ! an undefined value: the point is not drawn, as gnuplot (it still counts for the autoscale)
         hex = 'none'
      elseif (.not. ieee_is_finite(value)) then
         ! an infinity: the end of the palette at its side (gnuplot's cb2gray clamps it to the color range)
         hex = hex_color(p%rgb(merge(1.0_R8P, 0.0_R8P, (value > 0.0_R8P) .eqv. (cbaxis%lo < cbaxis%hi))))
      elseif (cbaxis%log .and. value <= 0.0_R8P) then
         hex = hex_color(p%rgb(merge(0.0_R8P, 1.0_R8P, cbaxis%lo < cbaxis%hi)))
      else
         hex = hex_color(p%rgb(cbaxis%to_unit(value)))
      endif
      endfunction cb_color

      pure function map_color(map, value) result(hex)
      !< Color of `value` in the named colormap `map`: over its range if set, else over the color axis.
      type(colormap_object), intent(in) :: map   !< Colormap.
      real(R8P),             intent(in) :: value !< Value.
      character(len=7)                  :: hex   !< Color.
      real(R8P)                         :: f     !< Fraction.

      if (.not. ieee_is_finite(value)) then
         hex = 'none'
      elseif (map%ranged) then
         f = 0.0_R8P
         if (map%range(2) /= map%range(1)) f = (value - map%range(1)) / (map%range(2) - map%range(1))
         hex = hex_color(map%palette%rgb(min(1.0_R8P, max(0.0_R8P, f))))
      elseif (cbaxis%log .and. value <= 0.0_R8P) then
         hex = hex_color(map%palette%rgb(merge(0.0_R8P, 1.0_R8P, cbaxis%lo < cbaxis%hi)))
      else
         hex = hex_color(map%palette%rgb(min(1.0_R8P, max(0.0_R8P, cbaxis%to_unit(value)))))
      endif
      endfunction map_color
   endsubroutine paint_series


   pure function notes_in_palette(self) result(yes)
   !< Whether a label of the panel is in a palette color (`set label ... tc palette`).
   class(axes_state), intent(in) :: self !< Panel.
   logical                        :: yes  !< Any.

   yes = .false.
   if (allocated(self%notes)) yes = any(self%notes%palette > 0_I4P)
   endfunction notes_in_palette


   pure subroutine note_palette_colors(notes, z, p, cbaxis)
   !< The colors of the labels in palette colors, gnuplot's: of their height `z` over the color axis (`tc palette z`),
   !< of a color axis value (`cb V`) or of a fraction (`frac F`) of the palette `p`.
   type(label_object), intent(inout) :: notes(:) !< Labels.
   real(R8P),          intent(in)    :: z(:)     !< Their heights (z of their positions).
   type(palette_object), intent(in)  :: p        !< Effective palette.
   type(axis_object),  intent(in)    :: cbaxis   !< Color axis.
   real(R8P)                         :: f        !< Palette fraction.
   integer(I4P)                      :: k        !< Label counter.

   do k = 1_I4P, size(notes, kind=I4P)
      select case (notes(k)%palette)
      case (1_I4P, 2_I4P)
         f = merge(z(min(k, size(z, kind=I4P))), notes(k)%palette_value, notes(k)%palette == 1_I4P)
         if (cbaxis%hi /= cbaxis%lo .and. .not. (cbaxis%log .and. f <= 0.0_R8P)) then
            f = min(1.0_R8P, max(0.0_R8P, cbaxis%to_unit(f)))
         else
            f = 0.0_R8P
         endif
      case (3_I4P)
         f = min(1.0_R8P, max(0.0_R8P, notes(k)%palette_value))
      case default
         cycle
      endselect
      notes(k)%color = hex_color(p%rgb(f))
   enddo
   endsubroutine note_palette_colors


   function effective_palette(palette, theme) result(p)
   !< `palette`, or the palette of the `theme` if it has the default colors: from the dark glass to the emissive colors
   !< (`vfd`), from the pale glass to the dark segments (`lcd`), quantized as `palette` (`maxcolors`).
   type(palette_object), intent(in) :: palette !< Panel palette.
   character(len=*),     intent(in) :: theme   !< Theme name.
   type(palette_object)             :: p       !< Palette.
   character(len=:), allocatable    :: bad     !< Unknown word, never set.

   p = palette
   if (.not. palette%is_default()) return
   select case (trim(theme))
   case ('vfd')
      call palette_words('defined (0 "#04070a", 0.55 "#3dffc6", 1 "#f5e663")', p, bad)
   case ('lcd')
      call palette_words('defined (0 "#c8d0b8", 1 "#0b3d2e")', p, bad)
   endselect
   p%maxcolors = palette%maxcolors
   endfunction effective_palette


   elemental function is_readout(self, s) result(is)
   !< Whether the `s`-th series is a readout.
   class(axes_state), intent(in) :: self !< Panel.
   integer(I4P),       intent(in) :: s    !< Series index.
   logical                        :: is   !< Readout.

   is = self%series(s)%style%with == WITH_READOUT
   endfunction is_readout


   pure function title_rows(self) result(rows)
   !< Lines of the title: one more per new line in it (gnuplot's "\n").
   class(axes_state), intent(in) :: self !< Panel.
   integer(I4P)                   :: rows !< Lines.
   integer(I4P)                   :: k    !< Character counter.

   rows = 1_I4P
   if (allocated(self%title)) rows = 1_I4P + count([(self%title(k:k) == new_line('a'), k = 1_I4P, len(self%title, kind=I4P))])
   endfunction title_rows


   pure function has_title(self) result(has)
   !< Whether the panel has a non-empty title.
   class(axes_state), intent(in) :: self !< Panel.
   logical                        :: has  !< The title is set.

   has = .false.
   if (allocated(self%title)) has = len(self%title) > 0
   endfunction has_title


   pure function gnuplot_tb_margins(self, b, font_size, height, above) result(tb)
   !< gnuplot 6.0's automatic top and bottom margins of a 2D panel on a vector device (boundary.c) [px], from its
   !< boundary `b`: the room place_plot_area leaves, and a vertical key wraps in (do_key_layout's plot bounds).
   class(axes_state),    intent(in) :: self      !< Panel.
   type(boundary_object), intent(in) :: b         !< gnuplot's boundary (panel_boundary).
   real(R8P),             intent(in) :: font_size !< Font size [px].
   real(R8P),             intent(in) :: height    !< Panel height [px].
   real(R8P),             intent(in) :: above     !< Room of a key above the plot [px].
   real(R8P)                         :: tb(2)     !< Top and bottom margins [px].

   ! top: the title, the x2 label above, a timestamp at the top, the x2 tick labels, a line, the outward x2 ticks;
   ! a key above
   tb(1) = b%title_textheight
   if (b%x2label_textheight + b%x2label_yoffset > 0.0_R8P) tb(1) = tb(1) + b%x2label_textheight
   if (self%stamp .and. self%stamp_top .and. .not. self%stamp_rotate) tb(1) = max(tb(1), b%v)
   tb(1) = tb(1) + b%x2tic_textheight + b%v + b%x2tic_height + above
   ! bottom: the outward ticks, the tick labels, the x label, a timestamp; a horizontal color box; at least 2 h_char
   tb(2) = b%xtic_height + b%xtic_textheight + max(0.0_R8P, b%xlabel_textheight)
   if (self%stamp .and. .not. self%stamp_top .and. .not. self%stamp_rotate) tb(2) = tb(2) + b%v
   if (self%colorbox .and. self%has_image(palette=.true.) .and. self%cbox%horizontal .and. .not. self%cbox%user) &
      tb(2) = tb(2) + self%colorbox_height(font_size)
   if (.not. tb(2) > 0.0_R8P) tb(2) = 2.0_R8P * b%h
   ! polar theta tics (gnuplot 6.0's boundary, probed at fonts 8-24 and 300-800 px high): two v_char off the top,
   ! then 5% of the plot's height off the bottom
   if (self%polar .and. self%ttics%mode /= TICS_NONE) then
      tb(1) = tb(1) + 2.0_R8P * b%v
      tb(2) = tb(2) + 0.05_R8P * (height - tb(1) - tb(2))
   endif
   endfunction gnuplot_tb_margins


   pure function text_lines(string) result(n)
   !< Lines of a text: one more per new line in it (gnuplot's "\n").
   character(len=*), intent(in) :: string !< Text.
   integer(I4P)                  :: n      !< Lines.
   integer(I4P)                  :: k      !< Character counter.

   n = 1_I4P + count([(string(k:k) == new_line('a'), k = 1_I4P, len(string, kind=I4P))])
   endfunction text_lines


   pure function colorbox_width(self, backend, font_size) result(room)
   !< Room of the color box at the right of the plot area: a gap, the box, a gap, its tick labels, the label [px].
   class(axes_state),    intent(in) :: self      !< Panel.
   class(backend_object), intent(in) :: backend   !< Output device, for text widths.
   real(R8P),             intent(in) :: font_size !< Font size [px].
   real(R8P)                         :: room      !< Width [px].
   integer(I4P)                      :: k         !< Tick counter.

   room = 2.0_R8P * GAP + COLORBOX_SIZE * font_size + GAP
   if (allocated(self%cbaxis%ticks)) then
      do k = 1_I4P, size(self%cbaxis%ticks, kind=I4P)
         room = max(room, 3.0_R8P * GAP + COLORBOX_SIZE * font_size + &
                    backend%text_width(self%cbaxis%ticks(k)%label, self%cbaxis%ticks(k)%sup, font_size))
      enddo
   endif
   if (self%cbaxis%has_label()) room = room + GAP + LINE_HEIGHT * font_size
   endfunction colorbox_width


   pure function colorbox_height(self, font_size) result(room)
   !< Room of a horizontal color box below the x labels: a gap, the box, its tick labels, the label [px].
   class(axes_state),    intent(in) :: self      !< Panel.
   real(R8P),             intent(in) :: font_size !< Font size [px].
   real(R8P)                         :: room      !< Height [px].

   room = 2.0_R8P * GAP + COLORBOX_SIZE * font_size
   if (allocated(self%cbaxis%ticks)) then
      if (any(self%cbaxis%ticks%major)) room = room + GAP + LINE_HEIGHT * font_size
   endif
   if (self%cbaxis%has_label()) room = room + GAP + LINE_HEIGHT * font_size
   endfunction colorbox_height


   subroutine data_label_lines(backend, x, y, text, anchor, angle, color, dx, dy, font_size)
   !< A data label (`with labels`) on several lines (`"a\nb"`): the first at the point, the next ones below it, as
   !< gnuplot; rotated, one line.
   class(backend_object), intent(inout) :: backend   !< Output device.
   real(R8P),             intent(in)    :: x         !< Anchor abscissa [unit].
   real(R8P),             intent(in)    :: y         !< Anchor ordinate [unit].
   character(len=*),      intent(in)    :: text      !< Text.
   character(len=*),      intent(in)    :: anchor    !< Horizontal anchor.
   real(R8P),             intent(in)    :: angle     !< Rotation [deg].
   character(len=*),      intent(in)    :: color     !< Color.
   real(R8P),             intent(in)    :: dx        !< Horizontal offset [px].
   real(R8P),             intent(in)    :: dy        !< Vertical offset [px, down].
   real(R8P),             intent(in)    :: font_size !< Font size [px].
   integer(I4P)                         :: a         !< Line start.
   integer(I4P)                         :: e         !< Line end.
   integer(I4P)                         :: line      !< Line counter.

   if (angle /= 0.0_R8P .or. index(text, new_line('a')) == 0) then
      call backend%data_label(x, y, text, anchor, angle, color, dx, dy)
      return
   endif
   a = 1_I4P
   line = 0_I4P
   do
      e = index(text(a:), new_line('a'), kind=I4P)
      if (e == 0_I4P) then
         e = len(text, kind=I4P)
      else
         e = a + e - 2_I4P
      endif
      call backend%data_label(x, y, text(a:e), anchor, angle, color, dx, dy + line * LINE_HEIGHT * font_size)
      a = e + 2_I4P
      line = line + 1_I4P
      if (a > len(text, kind=I4P)) exit
   enddo
   endsubroutine data_label_lines


   subroutine plain_ticks(self)
   !< On an enhanced text device, the tick labels of the `noenhanced` axes escaped, read as they are (their widths
   !< measured as drawn).
   class(axes_state), intent(inout) :: self !< Panel.

   call escape(self%xaxis)
   call escape(self%yaxis)
   call escape(self%y2axis)
   call escape(self%x2axis)
   call escape(self%cbaxis)
   contains
      subroutine escape(axis)
      !< The tick labels of `axis` escaped, if `noenhanced`.
      type(axis_object), intent(inout) :: axis !< Axis.
      integer(I4P)                     :: t    !< Tick counter.

      if (.not. (axis%tics%plain .and. allocated(axis%ticks))) return
      do t = 1_I4P, size(axis%ticks, kind=I4P)
         if (allocated(axis%ticks(t)%label)) axis%ticks(t)%label = markup_literal(axis%ticks(t)%label)
      enddo
      endsubroutine escape
   endsubroutine plain_ticks


   pure function time_attribute(axis) result(text)
   !< The input time format of a time axis (the viewer's mark of one), empty if numeric.
   type(axis_object), intent(in) :: axis !< Axis.
   character(len=:), allocatable :: text !< Attribute text.

   text = ''
   if (.not. axis%time .or. axis%log) return
   text = '%d/%m/%y,%H:%M'
   if (allocated(axis%timefmt)) text = axis%timefmt
   endfunction time_attribute


   pure subroutine one_line(ticks)
   !< Tick labels on several lines (new lines in them) joined on one line, a blank between the lines.
   type(tick_object), intent(inout) :: ticks(:) !< Ticks.
   integer(I4P)                     :: t        !< Tick counter.
   integer(I4P)                     :: k        !< New line position.

   do t = 1_I4P, size(ticks, kind=I4P)
      if (.not. allocated(ticks(t)%label)) cycle
      do
         k = index(ticks(t)%label, new_line('a'), kind=I4P)
         if (k == 0_I4P) exit
         ticks(t)%label(k:k) = ' '
      enddo
   enddo
   endsubroutine one_line


   pure function label_rows(ticks) result(rows)
   !< Lines of the tallest major tick label (new lines in it), at least 1.
   type(tick_object), intent(in) :: ticks(:) !< Ticks.
   integer(I4P)                  :: rows     !< Lines.
   integer(I4P)                  :: t        !< Tick counter.
   integer(I4P)                  :: k        !< Character counter.
   integer(I4P)                  :: n        !< Lines of a label.

   rows = 1_I4P
   do t = 1_I4P, size(ticks, kind=I4P)
      if (.not. ticks(t)%major .or. .not. allocated(ticks(t)%label)) cycle
      n = 1_I4P
      do k = 1_I4P, len(ticks(t)%label, kind=I4P)
         if (ticks(t)%label(k:k) == new_line('a')) n = n + 1_I4P
      enddo
      rows = max(rows, n)
   enddo
   endfunction label_rows


   pure function element_px(backend, font, font_size) result(size)
   !< The size [px] of a text element in `font` (the page's `font_size` if unset); on a text device, which has one
   !< cell, the page's.
   class(backend_object), intent(in) :: backend   !< Output device.
   type(font_object),     intent(in) :: font      !< Element font.
   real(R8P),             intent(in) :: font_size !< Page font size [px].
   real(R8P)                         :: size      !< Size [px].

   size = font_size
   if (.not. backend%row_height() > 0.0_R8P) size = font%size_px(font_size)
   endfunction element_px


   function row_step(backend, font_size) result(step)
   !< Distance between two lines of text [px]: a row of a text device, else a line height.
   class(backend_object), intent(in) :: backend   !< Output device.
   real(R8P),             intent(in) :: font_size !< Font size [px].
   real(R8P)                         :: step      !< Line step [px].

   step = backend%row_height()
   if (.not. step > 0.0_R8P) step = LINE_HEIGHT * font_size
   endfunction row_step


   subroutine text_rows(backend, x, y, text, anchor, step, color)
   !< A text on several lines (new lines in `text`), the first baseline at `y`, the next `step` lower, each anchored at
   !< `x` by `anchor`; in `color` unless blank.
   class(backend_object), intent(inout) :: backend !< Output device.
   real(R8P),             intent(in)    :: x       !< Anchor abscissa [px].
   real(R8P),             intent(in)    :: y       !< First baseline [px].
   character(len=*),      intent(in)    :: text    !< Text.
   character(len=*),      intent(in)    :: anchor  !< start, middle or end.
   real(R8P),             intent(in)    :: step    !< Line spacing [px].
   character(len=*),      intent(in)    :: color   !< Text color, the frame's if blank.
   integer(I4P)                         :: first   !< Line start.
   integer(I4P)                         :: k       !< New line position.
   integer(I4P)                         :: row     !< Line counter.

   first = 1_I4P
   row = 0_I4P
   do
      k = index(text(first:), new_line('a'), kind=I4P)
      if (k == 0_I4P) then
         k = len(text, kind=I4P) - first + 2_I4P
      endif
      if (len_trim(color) > 0) then
         call backend%text(x, y + real(row, R8P) * step, text(first:first + k - 2_I4P), anchor, color=color)
      else
         call backend%text(x, y + real(row, R8P) * step, text(first:first + k - 2_I4P), anchor)
      endif
      first = first + k
      row = row + 1_I4P
      if (first > len(text, kind=I4P)) exit
   enddo
   endsubroutine text_rows


   subroutine lines_text(backend, x, y, label, sup, step, color)
   !< A centred text on several lines (new lines in `label`), the first baseline at `y`, the next `step` lower; the
   !< superscript `sup` ends the last line; in `color` unless blank.
   class(backend_object), intent(inout) :: backend !< Output device.
   real(R8P),             intent(in)    :: x       !< Centre abscissa [px].
   real(R8P),             intent(in)    :: y       !< First baseline [px].
   character(len=*),      intent(in)    :: label   !< Text.
   character(len=*),      intent(in)    :: sup     !< Superscript.
   real(R8P),             intent(in)    :: step    !< Line spacing [px].
   character(len=*),      intent(in)    :: color   !< Text color, the frame's if blank.
   integer(I4P)                         :: first   !< Line start.
   integer(I4P)                         :: k       !< New line position.
   integer(I4P)                         :: row     !< Line counter.

   first = 1_I4P
   row = 0_I4P
   do
      k = index(label(first:), new_line('a'), kind=I4P)
      if (k == 0_I4P) exit
      if (len_trim(color) > 0) then
         call backend%text(x, y + real(row, R8P) * step, label(first:first + k - 2_I4P), 'middle', color=trim(color))
      else
         call backend%text(x, y + real(row, R8P) * step, label(first:first + k - 2_I4P), 'middle')
      endif
      first = first + k
      row = row + 1_I4P
   enddo
   if (len_trim(color) > 0) then
      call backend%text(x, y + real(row, R8P) * step, label(first:), 'middle', sup=sup, color=trim(color))
   else
      call backend%text(x, y + real(row, R8P) * step, label(first:), 'middle', sup=sup)
   endif
   endsubroutine lines_text


   subroutine tick_label(backend, tics, font_size, x, y, label, anchor, sup, rotate)
   !< A tick label at (`x`, `y`) [px], moved by the `offset` of its axis `tics` and in their `color` (the frame's if
   !< blank), turned by `rotate` [deg, clockwise] unless 0.
   class(backend_object), intent(inout) :: backend   !< Output device.
   type(tics_object),     intent(in)    :: tics      !< Axis tick settings.
   real(R8P),             intent(in)    :: font_size !< Font size [px].
   real(R8P),             intent(in)    :: x         !< Anchor abscissa [px].
   real(R8P),             intent(in)    :: y         !< Anchor ordinate (baseline) [px].
   character(len=*),      intent(in)    :: label     !< Text.
   character(len=*),      intent(in)    :: anchor    !< Horizontal anchor.
   character(len=*),      intent(in)    :: sup       !< Superscript.
   real(R8P),             intent(in)    :: rotate    !< Rotation [deg, clockwise], 0 for none.
   real(R8P)                            :: px        !< Abscissa moved.
   real(R8P)                            :: py        !< Ordinate moved.
   character(len=:), allocatable        :: text      !< Label written.
   character(len=:), allocatable        :: raised    !< Superscript written.

   px = x + label_dx(tics, font_size)
   py = y + label_dy(tics, font_size)
   text = label
   raised = sup
   if (backend%tex) call tex_tick(tics, text, raised)
   ! in the axis' font (gnuplot `set xtics font`), placed as the page's (gnuplot's layout)
   backend%font = tics%font
   if (rotate /= 0.0_R8P) then
      if (len_trim(tics%color) > 0) then
         call backend%text(px, py, text, anchor, sup=raised, rotate=rotate, color=trim(tics%color))
      else
         call backend%text(px, py, text, anchor, sup=raised, rotate=rotate)
      endif
   elseif (len_trim(tics%color) > 0) then
      call backend%text(px, py, text, anchor, sup=raised, color=trim(tics%color))
   else
      call backend%text(px, py, text, anchor, sup=raised)
   endif
   backend%font = font_object()
   endsubroutine tick_label


   pure subroutine tex_tick(tics, text, raised)
   !< A number of the default format in LaTeX math, as gnuplot's latex terminals ("$%h$"; a power of ten's exponent
   !< as `\times10^{n}` raised); other labels as they are.
   type(tics_object),             intent(in)    :: tics   !< Axis tick settings.
   character(len=:), allocatable, intent(inout) :: text   !< Label.
   character(len=:), allocatable, intent(inout) :: raised !< Superscript.
   character(len=:), allocatable                :: body   !< Label in LaTeX.
   integer(I4P)                                 :: j      !< Character.

   if (allocated(tics%format)) then
      if (len(tics%format) > 0) return
   endif
   if (len(text) == 0) return
   if (verify(text, '0123456789.-+eE '//achar(226)//achar(136)//achar(146)//achar(195)//achar(151)) > 0) return
   body = ''
   j = 1_I4P
   do while (j <= len(text, kind=I4P))
      ! U+2212 minus and U+00D7 times (UTF-8) as LaTeX's
      if (j + 2_I4P <= len(text, kind=I4P) .and. text(j:min(j + 2_I4P, len(text, kind=I4P))) == &
          achar(226)//achar(136)//achar(146)) then
         body = body//'-'
         j = j + 3_I4P
      elseif (j + 1_I4P <= len(text, kind=I4P) .and. text(j:min(j + 1_I4P, len(text, kind=I4P))) == &
              achar(195)//achar(151)) then
         body = body//achar(92)//'times'
         j = j + 2_I4P
      else
         body = body//text(j:j)
         j = j + 1_I4P
      endif
   enddo
   if (len(raised) > 0) body = body//'^{'//raised//'}'
   text = '$'//trim(body)//'$'
   raised = ''
   endsubroutine tex_tick


   subroutine draw_stamp(self, backend, x0, y0, height, font_size)
   !< gnuplot `set timestamp`: the date and time now (or SOURCE_DATE_EPOCH's) in the format, at the bottom left of the
   !< panel box (`top`: its top left), or reading upward along its left side (`rotate`), moved by the offset.
   class(axes_state),     intent(in)    :: self      !< Panel.
   class(backend_object), intent(inout) :: backend   !< Output device.
   real(R8P),             intent(in)    :: x0        !< Box left [px].
   real(R8P),             intent(in)    :: y0        !< Box top [px].
   real(R8P),             intent(in)    :: height    !< Box height [px].
   real(R8P),             intent(in)    :: font_size !< Font size [px].
   character(len=:), allocatable        :: text      !< The date and time.
   character(len=:), allocatable        :: anchor    !< Text anchor.
   real(R8P)                            :: x         !< Anchor abscissa [px].
   real(R8P)                            :: y         !< Anchor ordinate [px].

   text = strftime(trim(self%stamp_format), now_seconds())
   anchor = 'start'
   if (self%stamp_rotate) then
      x = x0 + 1.4_R8P * font_size
      if (self%stamp_top) then
         y = y0 + PAD
         anchor = 'end'
      else
         y = y0 + height - 1.5_R8P * font_size
      endif
   else
      x = x0 + 0.6_R8P * font_size
      if (self%stamp_top) then
         y = y0 + 1.8_R8P * font_size
      else
         y = y0 + height - 0.4_R8P * font_size
      endif
   endif
   x = x + self%stamp_offset(1) * CHAR_WIDTH * font_size
   y = y - self%stamp_offset(2) * CHAR_HEIGHT * font_size
   backend%font = self%stamp_font
   if (self%stamp_rotate .and. len_trim(self%stamp_color) > 0) then
      call backend%text(x, y, text, anchor, rotate=-90.0_R8P, color=trim(self%stamp_color))
   elseif (self%stamp_rotate) then
      call backend%text(x, y, text, anchor, rotate=-90.0_R8P)
   elseif (len_trim(self%stamp_color) > 0) then
      call backend%text(x, y, text, anchor, color=trim(self%stamp_color))
   else
      call backend%text(x, y, text, anchor)
   endif
   backend%font = font_object()
   endsubroutine draw_stamp


   pure function on_zero(tics, other) result(yes)
   !< Whether ticks set `axis` (`tics`) lie on the zero of the `other` axis: linear, with 0 in its range.
   type(tics_object), intent(in) :: tics  !< Tick settings.
   type(axis_object), intent(in) :: other !< The other coordinate's axis.
   logical                       :: yes   !< On the zero axis.
   real(R8P)                     :: u     !< Unit coordinate of 0.

   yes = .false.
   if (.not. tics%on_axis) return
   if (other%log) return
   u = other%to_unit(0.0_R8P)
   yes = u >= 0.0_R8P .and. u <= 1.0_R8P
   endfunction on_zero


   pure function limits(axis) result(yes)
   !< Whether the ticks and border side of `axis` are limited to its data range (`rangelimited`, with data).
   type(axis_object), intent(in) :: axis !< Axis.
   logical                       :: yes  !< Range limited.

   yes = axis%tics%rangelimited .and. axis%has_data
   endfunction limits


   pure function offset_px(offset, systems, plot, canvas, font_size, cell) result(d)
   !< A text offset on the page [px, x right, y down] (gnuplot's map_position_r): each coordinate in its system,
   !< `character` (0.6 of the font size wide, the font size high), `graph` (fractions of the `plot` width and height
   !< [px]) or `screen` (fractions of the `canvas`); y upward as given.
   real(R8P),        intent(in) :: offset(2)  !< Offset.
   character(len=*), intent(in) :: systems(2) !< Coordinate systems.
   real(R8P),        intent(in) :: plot(2)    !< Plot area width and height [px].
   real(R8P),        intent(in) :: canvas(2)  !< Page width and height [px].
   real(R8P),        intent(in) :: font_size  !< Font size [px].
   real(R8P), intent(in), optional :: cell(2) !< A character's width and height [px], the device's (else 0.7 and 1.5
                                              !< font sizes, gnuplot's svg).
   real(R8P)                    :: d(2)       !< Shift [px].
   real(R8P)                    :: unit(2)    !< Unit of each coordinate [px].
   integer(I4P)                 :: k          !< Coordinate.

   do k = 1_I4P, 2_I4P
      select case (trim(systems(k)))
      case ('graph')
         unit(k) = plot(k)
      case ('screen')
         unit(k) = canvas(k)
      case default
         unit(k) = merge(CHAR_WIDTH, CHAR_HEIGHT, k == 1_I4P) * font_size
         if (present(cell)) unit(k) = cell(k)
      endselect
   enddo
   d = [offset(1) * unit(1), -offset(2) * unit(2)]
   endfunction offset_px


   pure function in_range(axis, v) result(yes)
   !< Whether `v` lies within the range of `axis` (its ends included, a hair of tolerance).
   type(axis_object), intent(in) :: axis !< Axis.
   real(R8P),         intent(in) :: v    !< Value.
   logical                       :: yes  !< Inside.
   real(R8P)                     :: tol  !< Tolerance.

   tol = 1.0e-9_R8P * abs(axis%hi - axis%lo)
   yes = v >= min(axis%lo, axis%hi) - tol .and. v <= max(axis%lo, axis%hi) + tol
   endfunction in_range


   pure function within(axis, v) result(yes)
   !< Whether a tick at `v` is drawn: always, or within the data range of a `rangelimited` axis (a hair of tolerance).
   type(axis_object), intent(in) :: axis !< Axis.
   real(R8P),         intent(in) :: v    !< Tick value.
   logical                       :: yes  !< Drawn.
   real(R8P)                     :: tol  !< Tolerance.

   yes = .true.
   if (.not. limits(axis)) return
   tol = 1.0e-9_R8P * max(abs(axis%data_hi - axis%data_lo), abs(axis%data_hi), abs(axis%data_lo), tiny(1.0_R8P))
   yes = v >= axis%data_lo - tol .and. v <= axis%data_hi + tol
   endfunction within


   pure function label_dx(tics, font_size) result(dx)
   !< Horizontal shift of the tick labels of `tics` [px]: their `offset` in characters.
   type(tics_object), intent(in) :: tics      !< Axis tick settings.
   real(R8P),         intent(in) :: font_size !< Font size [px].
   real(R8P)                     :: dx        !< Shift, right.

   dx = tics%offset(1) * CHAR_WIDTH * font_size
   endfunction label_dx


   pure function label_dy(tics, font_size) result(dy)
   !< Vertical shift of the tick labels of `tics` [px]: their `offset` in characters (y up).
   type(tics_object), intent(in) :: tics      !< Axis tick settings.
   real(R8P),         intent(in) :: font_size !< Font size [px].
   real(R8P)                     :: dy        !< Shift, down.

   dy = -tics%offset(2) * CHAR_HEIGHT * font_size
   endfunction label_dy


   pure subroutine axes_names(names, x, y, y2, bad, cb, x2)
   !< Axes named by gnuplot's concatenated axis names, e.g. `x`, `y2`, `xy`, `xyy2`, `cb`, `x2`: each found one sets its
   !< flag (the others are left unchanged); `bad` is the first unsupported rest (`cb` or `x2` without their flag
   !< present), empty if none.
   character(len=*),              intent(in)    :: names !< Axis names.
   logical,                       intent(inout) :: x     !< x named.
   logical,                       intent(inout) :: y     !< y named.
   logical,                       intent(inout) :: y2    !< y2 named.
   character(len=:), allocatable, intent(out)   :: bad   !< Unsupported rest, empty if none.
   logical,             optional, intent(inout) :: cb    !< cb (color axis) named.
   logical,             optional, intent(inout) :: x2    !< x2 named.
   integer(I4P)                                 :: i     !< Character counter.
   logical                                      :: two   !< A `2` follows.

   bad = ''
   i = 1_I4P
   do while (i <= len(names))
      two = .false.
      if (i < len(names)) two = names(i + 1:i + 1) == '2'
      if (present(cb) .and. i < len(names)) then
         if (names(i:i + 1) == 'cb') then
            cb = .true.
            i = i + 2_I4P
            cycle
         endif
      endif
      if (names(i:i) == 'y' .and. two) then
         y2 = .true.
      elseif (names(i:i) == 'x' .and. two .and. present(x2)) then
         x2 = .true.
      elseif (names(i:i) == 'x' .and. .not. two) then
         x = .true.
      elseif (names(i:i) == 'y') then
         y = .true.
      else
         bad = names(i:)
         return
      endif
      i = i + merge(2_I4P, 1_I4P, two)
   enddo
   endsubroutine axes_names


   pure subroutine readout_position(words, horizontal, vertical, layout, bad)
   !< Update the readout block position from the `set key` position words inside the plot area (see `key_position`):
   !< `outside`, `below` and `above` are not readout positions.
   character(len=*),              intent(in)    :: words      !< Blank separated words.
   character(len=6),              intent(inout) :: horizontal !< Horizontal position.
   character(len=6),              intent(inout) :: vertical   !< Vertical position.
   logical,                       intent(inout) :: layout     !< Readouts side by side.
   character(len=:), allocatable, intent(out)   :: bad        !< First word not a position, empty if none.
   logical                                      :: outside    !< Outside the plot area.
   character(len=6)                             :: margin     !< Margin.

   outside = .false.
   margin = ''
   call key_position(words, horizontal, vertical, outside, margin, layout, bad)
   if (len(bad) == 0 .and. (outside .or. len_trim(margin) > 0)) &
      bad = 'outside/above/below (readouts lie inside the plot area)'
   endsubroutine readout_position


   pure subroutine key_position(words, horizontal, vertical, outside, margin, layout, bad)
   !< Update the key position from gnuplot `set key` position words, applied in order: `left`, `right`, `top`,
   !< `bottom`, and `center`, which centres the direction not given yet by `words` (both if none, as gnuplot);
   !< `inside`, `outside`; `below` (`under`) and `above` (`over`), centred rows below or above the plot; the margins
   !< `lmargin`, `rmargin` (outside, left or right, keeping the vertical position), `tmargin`, `bmargin` (above or below
   !< the plot, keeping the horizontal position and the layout), as gnuplot; `horizontal`, `vertical` the layout of the
   !< entries.
   character(len=*),              intent(in)    :: words      !< Blank separated words.
   character(len=6),              intent(inout) :: horizontal !< Horizontal position.
   character(len=6),              intent(inout) :: vertical   !< Vertical position.
   logical,                       intent(inout) :: outside    !< Outside the plot area.
   character(len=6),              intent(inout) :: margin     !< `top`, `bottom` or empty.
   logical,                       intent(inout) :: layout     !< Entries side by side.
   character(len=:), allocatable, intent(out)   :: bad        !< First word not a position, empty if none.
   character(len=:), allocatable                :: word       !< Current word.
   integer(I4P)                                 :: start      !< Word start.
   integer(I4P)                                 :: finish     !< Word end.
   logical                                      :: h_set      !< Horizontal position given.
   logical                                      :: v_set      !< Vertical position given.

   bad = ''
   h_set = .false.
   v_set = .false.
   start = 1_I4P
   do while (start <= len(words))
      if (words(start:start) == ' ') then
         start = start + 1_I4P
         cycle
      endif
      finish = index(words(start:), ' ', kind=I4P)
      if (finish == 0_I4P) then
         finish = len(words, kind=I4P)
      else
         finish = start + finish - 2_I4P
      endif
      word = words(start:finish)
      start = finish + 1_I4P
      select case (word)
      case ('left', 'right')
         horizontal = word
         h_set = .true.
      case ('top', 'bottom')
         vertical = word
         v_set = .true.
      case ('center')
         if (h_set .and. .not. v_set) then
            vertical = 'center'
         elseif (v_set .and. .not. h_set) then
            horizontal = 'center'
         else
            horizontal = 'center'
            vertical = 'center'
         endif
      case ('inside', 'ins')
         outside = .false.
         margin = ''
      case ('outside', 'out')
         outside = .true.
         margin = ''
      case ('below', 'under', 'above', 'over')
         margin = merge('bottom', 'top   ', word == 'below' .or. word == 'under')
         horizontal = 'center'
         h_set = .false.
         layout = .true.
      case ('lmargin', 'lm', 'rmargin', 'rm')
         outside = .true.
         margin = ''
         horizontal = merge('left ', 'right', word(1:1) == 'l')
         h_set = .true.
      case ('tmargin', 'tm', 'bmargin', 'bm')
         margin = merge('top   ', 'bottom', word(1:1) == 't')
      case ('horizontal', 'horiz')
         layout = .true.
      case ('vertical', 'vert')
         layout = .false.
      case default
         bad = word
         return
      endselect
   enddo
   endsubroutine key_position


   pure subroutine histep_edges_of(x, left, right)
   !< Edges of the steps of `histeps` through `x`: halfway to the neighbours, the end steps symmetric (gnuplot), in data
   !< space.
   real(R8P),              intent(in)  :: x(:)     !< Abscissae.
   real(R8P), allocatable, intent(out) :: left(:)  !< Left edges.
   real(R8P), allocatable, intent(out) :: right(:) !< Right edges.
   integer(I4P)                        :: n        !< Points.

   n = size(x, kind=I4P)
   allocate(left(n), right(n))
   if (n == 0_I4P) return
   if (n == 1_I4P) then
      left = x - 0.5_R8P
      right = x + 0.5_R8P
      return
   endif
   left(2:n) = 0.5_R8P * (x(1:n - 1) + x(2:n))
   right(1:n - 1) = left(2:n)
   left(1) = x(1) - (left(2) - x(1))
   right(n) = x(n) + (x(n) - right(n - 1))
   endsubroutine histep_edges_of


   pure subroutine box_edges_of(x, boxwidth, relative, left, right)
   !< Edges of the boxes at `x`: halfway to the neighbours (gnuplot's auto width, the end boxes symmetric), scaled by a
   !< relative `boxwidth`; or `boxwidth` itself (positive, not `relative`).
   real(R8P),              intent(in)  :: x(:)     !< Abscissae.
   real(R8P),              intent(in)  :: boxwidth !< `set boxwidth`, not positive if unset.
   logical,                intent(in)  :: relative !< `boxwidth` relative to the auto width.
   real(R8P), allocatable, intent(out) :: left(:)  !< Left edges.
   real(R8P), allocatable, intent(out) :: right(:) !< Right edges.
   real(R8P)                           :: dl       !< Distance to the previous point.
   real(R8P)                           :: dr       !< Distance to the next point.
   integer(I4P)                        :: n        !< Points.
   integer(I4P)                        :: i        !< Counter.

   n = size(x, kind=I4P)
   allocate(left(n), right(n))
   do i = 1_I4P, n
      dl = huge(1.0_R8P)
      dr = huge(1.0_R8P)
      if (i > 1_I4P) then
         if (ieee_is_finite(x(i - 1_I4P)) .and. ieee_is_finite(x(i))) dl = x(i) - x(i - 1_I4P)
      endif
      if (i < n) then
         if (ieee_is_finite(x(i + 1_I4P)) .and. ieee_is_finite(x(i))) dr = x(i + 1_I4P) - x(i)
      endif
      if (dl == huge(1.0_R8P)) dl = dr
      if (dr == huge(1.0_R8P)) dr = dl
      ! a single box: unit width
      if (dl == huge(1.0_R8P)) then
         dl = 1.0_R8P
         dr = 1.0_R8P
      endif
      dl = 0.5_R8P * dl
      dr = 0.5_R8P * dr
      if (boxwidth > 0.0_R8P) then
         if (relative) then
            dl = boxwidth * dl
            dr = boxwidth * dr
         else
            dl = 0.5_R8P * boxwidth
            dr = dl
         endif
      endif
      left(i) = x(i) - dl
      right(i) = x(i) + dr
   enddo
   endsubroutine box_edges_of


   subroutine wall_polygon(k, fc, fs, lw, obj, err)
   !< Grid wall `k` (y0, x0, y1, x1, z0) with gnuplot's default style and the options: a module procedure, not an
   !< internal one of set_wall (nvfortran 26.9 corrupted the figure through one).
   integer(I4P),                  intent(in)           :: k   !< Wall.
   character(len=*),              intent(in), optional :: fc  !< Fill color.
   character(len=*),              intent(in), optional :: fs  !< Fill style words.
   real(R8P),                     intent(in), optional :: lw  !< Border width [px].
   type(shape_object),            intent(out)          :: obj !< The wall.
   character(len=:), allocatable, intent(out)          :: err !< Error message, empty on success.
   real(R8P), parameter :: CORNERS(3, 4, 5) = reshape([ &
      0.0_R8P, 0.0_R8P, 0.0_R8P,  0.0_R8P, 0.0_R8P, 1.0_R8P,  1.0_R8P, 0.0_R8P, 1.0_R8P,  1.0_R8P, 0.0_R8P, 0.0_R8P, &
      0.0_R8P, 0.0_R8P, 0.0_R8P,  0.0_R8P, 1.0_R8P, 0.0_R8P,  0.0_R8P, 1.0_R8P, 1.0_R8P,  0.0_R8P, 0.0_R8P, 1.0_R8P, &
      0.0_R8P, 1.0_R8P, 0.0_R8P,  1.0_R8P, 1.0_R8P, 0.0_R8P,  1.0_R8P, 1.0_R8P, 1.0_R8P,  0.0_R8P, 1.0_R8P, 1.0_R8P, &
      1.0_R8P, 0.0_R8P, 0.0_R8P,  1.0_R8P, 0.0_R8P, 1.0_R8P,  1.0_R8P, 1.0_R8P, 1.0_R8P,  1.0_R8P, 1.0_R8P, 0.0_R8P, &
      0.0_R8P, 0.0_R8P, 0.0_R8P,  1.0_R8P, 0.0_R8P, 0.0_R8P,  1.0_R8P, 1.0_R8P, 0.0_R8P,  0.0_R8P, 1.0_R8P, 0.0_R8P], &
      [3, 4, 5]) !< Graph corners of each wall, as gnuplot's.
   character(len=7), parameter :: COLORS(5) = ['#cdb79e', '#228b22', '#cdb79e', '#228b22', '#a0b6cd'] !< gnuplot's
                                                                                       !< WALL_Y/X/Z_COLOR.
   character(len=:), allocatable :: bad !< Unknown fill word.
   integer(I4P)                  :: c   !< Corner.
   integer(I4P)                  :: m   !< Its column.

   obj%kind = 'polygon'
   allocate(obj%points(5))
   do c = 1_I4P, 5_I4P
      m = 1_I4P + mod(c - 1_I4P, 4_I4P)
      obj%points(c)%x = CORNERS(1, m, k)
      obj%points(c)%y = CORNERS(2, m, k)
      obj%points(c)%z = CORNERS(3, m, k)
      obj%points(c)%sx = 'graph'
      obj%points(c)%sy = 'graph'
      obj%points(c)%sz = 'graph'
   enddo
   call fill_style('transparent solid 0.5 border', obj%style, bad)
   obj%style%color = COLORS(k)
   if (present(fc)) obj%style%color = fc
   err = ''
   if (present(fs)) then
      call fill_style(fs, obj%style, bad)
      if (len(bad) > 0) then
         err = 'foresight: set_wall: unsupported fill style "'//bad//'"'
         return
      endif
   endif
   obj%style%border_color = 'black'
   if (present(lw)) obj%style%linewidth = lw
   obj%layer = 'fb'
   endsubroutine wall_polygon

   function panels_alt_text(title, enhanced, panels) result(alt)
   !< Alternative text for `panels` and multiplot `title`.
   character(len=*),  intent(in)           :: title     !< Multiplot title.
   logical,           intent(in)           :: enhanced  !< Strip enhanced markup when true.
   class(axes_state), intent(in), optional :: panels(:) !< Panels.
   character(len=:), allocatable           :: alt       !< Alternative text.
   character(len=:), allocatable           :: part      !< A panel's text.
   character(len=:), allocatable           :: names     !< Key titles.
   integer(I4P)                            :: n         !< Panels.
   integer(I4P)                            :: p         !< Panel counter.
   integer(I4P)                            :: k         !< Series counter.

   alt = ''
   if (len_trim(title) > 0) alt = 'Figure: '//sentence(title)//' '
   n = 0_I4P
   if (present(panels)) n = size(panels, kind=I4P)
   do p = 1_I4P, n
      associate(panel => panels(p))
         if (panel%three_d) then
            part = 'Surface plot'
         else
            part = 'Plot'
         endif
         if (n > 1_I4P) part = 'Panel '//trim(str_int(p))//', '//to_lower_first(part)
         if (allocated(panel%title)) then
            if (len_trim(panel%title) > 0) part = part//': '//sentence(panel%title)
         endif
         if (part(len(part):len(part)) /= '.') part = part//'.'
         call axis_part(panel%xaxis, 'x')
         call axis_part(panel%x2axis, 'x2')
         call axis_part(panel%yaxis, 'y')
         call axis_part(panel%y2axis, 'y2')
         if (panel%three_d) call axis_part(panel%zaxis, 'z')
         call axis_part(panel%cbaxis, 'Color')
         names = ''
         if (allocated(panel%series)) then
            do k = 1_I4P, size(panel%series, kind=I4P)
               if (.not. allocated(panel%series(k)%title)) cycle
               if (len_trim(panel%series(k)%title) == 0) cycle
               if (len(names) > 0) names = names//', '
               names = names//plain(panel%series(k)%title)
            enddo
         endif
         if (len(names) > 0) part = part//' Series: '//sentence(names)
      endassociate
      alt = alt//part//' '
   enddo
   alt = trim(alt)
   if (len(alt) == 0) alt = 'Plot.'
   contains
      subroutine axis_part(axis, name)
      type(axis_object), intent(in) :: axis
      character(len=*),  intent(in) :: name

      if (.not. allocated(axis%label)) return
      if (len_trim(axis%label) == 0) return
      part = part//' '//name//' axis: '//sentence(axis%label)
      endsubroutine axis_part

      function plain(text) result(out)
      character(len=*), intent(in)  :: text
      character(len=:), allocatable :: out

      if (enhanced .and. .not. has_math(text)) then
         out = trim(adjustl(markup_plain(text)))
      else
         out = trim(adjustl(text))
      endif
      endfunction plain

      function sentence(text) result(out)
      character(len=*), intent(in)  :: text
      character(len=:), allocatable :: out

      out = plain(text)
      if (len(out) == 0) return
      if (scan(out(len(out):len(out)), '.!?') == 0) out = out//'.'
      endfunction sentence

      function to_lower_first(text) result(out)
      character(len=*), intent(in)  :: text
      character(len=:), allocatable :: out

      out = text
      if (len(out) > 0) then
         if (out(1:1) >= 'A' .and. out(1:1) <= 'Z') out(1:1) = achar(iachar(out(1:1)) + 32)
      endif
      endfunction to_lower_first

      function str_int(i) result(out)
      integer(I4P), intent(in) :: i
      character(len=12)        :: out

      write(out, '(I0)') i
      endfunction str_int
   endfunction panels_alt_text

endmodule foresight_axes_state
