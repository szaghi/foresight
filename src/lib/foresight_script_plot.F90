!< foresight_script_plot, `plot` and `splot` item evaluation, filtering and series construction.
module foresight_script_plot
!< foresight_script_plot, `plot` and `splot` item evaluation, filtering and series construction.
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
use foresight_script_binary
use foresight_script_annotations, only : voxel_items
use foresight_script_plot_helpers

implicit none
private
public :: script_plot_command
public :: plot_items

contains
   recursive subroutine script_plot_command(self, tokens, text, iostat, iomsg, three_d)
   !< `plot` and `splot` (`three_d`) (plot_items), gnuplot's binary arrays (`'file' binary array=...`) first read into
   !< datablocks.
   class(script_state),          intent(inout) :: self      !< Interpreter.
   type(token_object),            intent(in)    :: tokens(:) !< Items tokens.
   character(len=*),              intent(in)    :: text      !< Text the tokens come from, for function titles.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   logical,             optional, intent(in)    :: three_d   !< A splot.
   logical                                      :: splot_mode !< A splot.
   type(token_object), allocatable              :: items(:)  !< Tokens, binary files as datablocks.
   type(token_object), allocatable              :: unrolled(:) !< Tokens, the iterations of mesh items written out.
   type(token_object), allocatable              :: sparse(:) !< Tokens, sparse matrices as datablocks.
   integer(I4P)                                 :: k         !< Token counter.
   logical                                      :: binary    !< A binary file among the items.
   logical                                      :: has_sparse !< A sparse matrix among the items.

   splot_mode = .false.
   if (present(three_d)) splot_mode = three_d
   ! fields of a simulation (`'file' mesh ...`): data in memory first, the items then as any others
   if (has_mesh(tokens)) then
      call unroll_meshes(self, tokens, unrolled, iostat, iomsg)
      if (iostat == 0_I4P .and. size(unrolled) == 0) return ! iterations over nothing
      if (iostat == 0_I4P) call mesh_items(self, unrolled, .false., items, iostat, iomsg)
      if (iostat /= 0_I4P) then
         iomsg = 'plot: '//iomsg
         return
      endif
      call self%plot_command(items, text, iostat, iomsg, three_d=three_d)
      return
   endif
   ! voxel grid items of a splot (`$grid with points|dots|isosurface`) as datablocks first
   if (splot_mode) then
      binary = .false.
      do k = 1_I4P, size(tokens, kind=I4P)
         if (tokens(k)%kind == TOKEN_WORD) binary = binary .or. vgrid_index(self, tokens(k)%text) > 0_I4P
      enddo
      if (binary) then
         call voxel_items(self, tokens, items, iostat, iomsg)
         if (iostat /= 0_I4P) return
         call self%plot_command(items, text, iostat, iomsg, three_d=.true.)
         return
      endif
   endif
   binary = .false.
   has_sparse = .false.
   do k = 2_I4P, size(tokens, kind=I4P)
      if (tokens(k)%kind == TOKEN_WORD .and. tokens(k)%text == 'binary') binary = .true.
      if (tokens(k)%kind == TOKEN_WORD .and. tokens(k)%text == 'sparse') has_sparse = .true.
   enddo
   if (has_sparse) then
      ! gnuplot's sparse matrix=(C,R): the points binned into a full grid, a datablock
      call sparse_items(self, tokens, sparse, iostat, iomsg)
      if (iostat /= 0_I4P) return
      call plot_items(self, sparse, text, iostat, iomsg, splot_mode)
      return
   endif
   has_sparse = .false.
   do k = 2_I4P, size(tokens, kind=I4P)
      if (tokens(k)%kind == TOKEN_WORD .and. (tokens(k)%text == 'rowheaders' .or. tokens(k)%text == 'columnheaders')) &
         has_sparse = .true.
   enddo
   if (has_sparse) then
      ! gnuplot's matrix rowheaders|columnheaders: the plain matrix a datablock, the headers the tick labels
      call matrix_header_items(self, tokens, sparse, iostat, iomsg)
      if (iostat /= 0_I4P) return
      call plot_items(self, sparse, text, iostat, iomsg, splot_mode)
      return
   endif
   if (.not. binary) then
      ! an array element at an item's start (`splot for [i=1:3] U[i], v, ...`) one word, as in an expression
      call array_elements(self, tokens, text, items)
      call plot_items(self, items, text, iostat, iomsg, splot_mode)
      return
   endif
   call binary_items(self, tokens, splot_mode, items, iostat, iomsg)
   if (iostat /= 0_I4P) return
   call plot_items(self, items, text, iostat, iomsg, splot_mode)
   endsubroutine script_plot_command


   recursive subroutine plot_items(self, tokens, text, iostat, iomsg, splot_mode)
   !< `plot` items: each a data file or a function with modifiers, comma separated; replaces the previous plot and
   !< renders it.
   !<
   !< Functions are sampled once all the items are read: their x range depends on the data of the whole plot, as gnuplot.
   !< Until then each holds its place (its color, its key row) as an empty series.
   !<
   !< `splot` (`splot_mode`, gnuplot 6.0's): the items have a z, the third using field, read as the last column and kept
   !< apart (`zfield`), so that the other fields are the styles' plot fields; a function of x and y is sampled on its
   !< iso-curves (`function_rows`), a matrix becomes rows x y z (`matrix_rows`), both read as data. The series keep their
   !< heights and scans (`attach_z`): the blocks of the data, separated by blank lines.
   class(script_state),          intent(inout) :: self      !< Interpreter.
   type(token_object),            intent(in)    :: tokens(:) !< Items tokens.
   character(len=*),              intent(in)    :: text      !< Text the tokens come from, for function titles.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   logical,                       intent(in)    :: splot_mode !< A splot.
   type(expression_object)                      :: zfield    !< The z field of a splot item.
   type(expression_object)                      :: wfield    !< The weight field of a splot item smoothed by acsplines.
   character(len=:), allocatable                :: smooth3d  !< splot's smoothing of the item's scans, empty for none.
   real(R8P),        allocatable                :: w3(:)     !< Weights of the splot item's points (acsplines), or the
                                                                 !< z deltas of its vectors (`dz_read`).
   logical                                      :: dz_read   !< The z deltas of splot's vectors read in `wfield`.
   logical                                      :: z_read    !< `zfield` read as the last column of the values.
   logical                                      :: one_column3d !< A splot of one data column: z, x and y the point
                                                                !< and scan numbers.
   real(R8P),        allocatable                :: z3(:)     !< The heights of the splot item.
   integer(I4P),     allocatable                :: row_sets(:) !< Dataset of each row, -1 for the breaks.
   character(len=:), allocatable                :: generated !< Rows of a splot function or matrix.
   integer(I4P)                                 :: grid_rows !< Scans of a splot function's grid, 0: all scans.
   character(len=:), allocatable                :: shown_spec !< The using spec as written, for the title.
   character(len=:), allocatable                :: para_fields !< A parametric splot item: its x, y, z functions as
                                                               !< using fields of its u, v grid.
   integer(I4P)                                 :: item_first !< First token of the item (its file).
   integer(I4P)                                 :: title_to  !< Last token of the automatic title: the file and its
                                                             !< data options after it (index, every, using, matrix).
   logical                                      :: other_seen !< An option other than the data ones met.
   character(len=:), allocatable                :: option_word !< The current option as written.
   logical                                      :: item_nocontours !< `nocontours`: no contour lines of the item.
   logical                                      :: item_nohidden !< `nohidden3d`: the item out of the hidden surfaces.
   logical                                      :: item_contour_labels !< `with labels` of a function: its contour labels.
   logical                                      :: contour_texts !< `with labels` without texts: contour labels.
   logical                                      :: item_nosurface  !< `nosurface`: the item's surface not drawn.
   logical                                      :: item_nogrid     !< `nogrid`: the item's data not gridded (dgrid3d).
   logical                                      :: item_mask       !< `mask`: the item masked by the `with mask` polygons.
   type(datafile_object)                        :: data      !< Current data file.
   type(expression_object)                      :: func      !< Current function.
   type(expression_object), allocatable         :: functions(:) !< Functions of the plot.
   type(expression_object), allocatable         :: yfunctions(:) !< y(t) of the parametric functions, in their order.
   type(expression_object)                      :: yfunc     !< Current y(t) of a parametric pair.
   integer(I4P),            allocatable         :: slots(:)  !< Series index of each function.
   logical,                 allocatable         :: sharpens(:) !< Each function sharpened (gnuplot `sharpen`).
   integer(I4P)                                 :: spider_group !< Spider plot group (gnuplot `newspiderplot`).
   logical                                      :: sharpen_item !< The item is sharpened.
   integer(I4P)                                 :: hull      !< `convexhull` 1, `concavehull` 2, `delaunay` 3, none 0.
   real(R8P)                                    :: hull_expand !< `expand D` of the hull, 0 for none.
   logical                                      :: surface_item !< A polar gridded surface (`with surface`).
   logical                                      :: ps_var    !< `ps variable`: each point's size from a column.
   logical                                      :: pt_var    !< `pt variable`: each point's type from a column.
   logical                                      :: zsort_item !< `zsort`: the points drawn in the order of their z.
   logical                                      :: hypertext !< `with labels hypertext`: the texts on mouse-over.
   real(R8P), allocatable                       :: point_sizes(:) !< The sizes of `ps variable`.
   integer(I4P), allocatable                    :: point_types(:) !< The types of `pt variable`.
   character(len=:), allocatable                :: axes      !< Item axes, `x1y1`, `x1y2`, `x2y1` or `x2y2`.
   character(len=:), allocatable                :: file      !< Item data file.
   character(len=:), allocatable                :: written   !< Item data file as written, for the automatic title.
   character(len=:), allocatable                :: spec      !< `using` specification as written, empty if none.
   character(len=:), allocatable                :: using     !< `using` keyword as written.
   character(len=1)                             :: quote     !< Quote of the data file.
   character(len=:), allocatable                :: loaded    !< File in `data`.
   character(len=:), allocatable                :: fill_rgb  !< Fill color of the item (`fc`), unallocated if none.
   logical                                      :: head_skipped !< `notitle columnhead`: the first row a header.
   logical                                      :: keyentry  !< The item is gnuplot's `keyentry`.
   character(len=:), allocatable                :: keyentry_text !< Its text sample (`keyentry "text"`), empty if none.
   logical                                      :: keyentry_blank !< A keyentry without sample (`with labels`, or
                                                                  !< no `with`).
   logical                                      :: with_given !< The item has its `with`.
   logical                                      :: cfill      !< `with contourfill`.
   logical                                      :: zerr       !< `with zerrorfill`.
   real(R8P),        allocatable                :: zerr_lo(:) !< Its low ends.
   real(R8P),        allocatable                :: zerr_hi(:) !< Its high ends.
   integer(I4P)                                 :: loaded_skip !< Lines it skipped (`skip N`).
   character(len=:), allocatable                :: word      !< Modifier.
   character(len=:), allocatable                :: title     !< Item title.
   character(len=:), allocatable                :: with      !< Item style.
   character(len=:), allocatable                :: filter    !< Item `smooth` filter, empty for none.
   real(R8P)                                    :: bandwidth !< kdensity bandwidth, default if not positive.
   logical                                      :: binned    !< `bins`: the item is binned.
   integer(I4P)                                 :: nbins     !< `bins=N`, the number of bins (`set samples` if absent).
   real(R8P)                                    :: binrange(2) !< `binrange [lo:hi]`, equal ends for the data's.
   real(R8P)                                    :: binwidth  !< `binwidth=W`, not positive if absent.
   logical                                      :: binavg    !< `binvalue=avg`.
   real(R8P)                                    :: bin_edges(2) !< Outer edges of the bins.
   logical                                      :: lcvar     !< lc variable: the colors from the last using column.
   logical                                      :: box_lcvar !< lc variable on boxplot factors: a linetype per factor.
   integer(I4P)                                 :: item_lt   !< The item's `lt N`, 0 if not given.
   logical                                      :: item_noauto !< The item out of the autoscaling (`noautoscale`).
   logical                                      :: item_smooth !< An image interpolated (`with image interpolate`).
   logical                                      :: item_uncounted !< An item of foresight's (`__uncounted`, a 3D
                                                                  !< image's pixel centres): no linetype used up.
   logical                                      :: lcz       !< lc palette z: the palette values from the last column.
   character(len=:), allocatable                :: palette_lc !< `lc palette` marker of the item, empty for none.
   real(R8P),        allocatable                :: zcolors(:) !< Palette values of the points (`lc palette z`).
   logical                                      :: arrow_var    !< `arrowstyle variable`: a style per arrow.
   logical                                      :: string_next  !< A quoted string after the option word.
   logical                                      :: single_offset !< A label offset X alone.
   logical                                      :: band_smooth  !< A smoothed band of filledcurves (x:y1:y2).
   real(R8P),        allocatable                :: band_low(:)  !< Its second curve smoothed.
   logical                                      :: at_next      !< The word `at` after the option word.
   real(R8P),        allocatable                :: arrow_tags(:) !< Arrow style of each arrow (`arrowstyle variable`).
   real(R8P),        allocatable                :: arrow_z(:)    !< Palette value of each arrow (its style's
                                                                  !< `lc palette z`).
   character(len=24), allocatable               :: point_colors(:) !< Point colors of lc variable.
   real(R8P),        allocatable                :: rgb_packed(:) !< Packed colors of pm3d `lc rgb variable`.
   logical                                      :: rgb_lines     !< `lc rgb variable` lines (not pm3d).
   character(len=:), allocatable                :: format    !< Item readout format, unallocated if not given.
   character(len=:), allocatable                :: shaping   !< Item option a readout does not take, empty if none.
   character(len=:), allocatable                :: fs        !< Item fill style words, unallocated if not given.
   real(R8P),        allocatable                :: base      !< Baseline of `filledcurves y=V`, unallocated if none.
   real(R8P),        allocatable                :: widths(:) !< Box widths, `using x:y:width`.
   real(R8P),        allocatable                :: hole      !< Pie hole fraction (`donut F`), unallocated for none.
   real(R8P),        allocatable                :: gauge_scale(:) !< Gauge scale (`range [A:B]`), unallocated for none.
   integer(I4P)                                 :: cells     !< Gauge cells (`segments N`), 0 for none.
   logical                                      :: rose_linear !< Rose radius by value (`linear`).
   real(R8P),        allocatable                :: whisker   !< Candlestick whisker crossbars (`whiskerbars [F]`).
   real(R8P),        allocatable                :: closes(:) !< Closing values of candlesticks and finance bars.
   character(len=:), allocatable                :: heads     !< Arrowhead words of vectors and arrows.
   real(R8P)                                    :: item_head(2) !< Their head length (0 the default) and angle [deg].
   integer(I4P)                                 :: title_at  !< Title place: 0 the key, 1 beginning, 2 end, 3 at X,Y.
   integer(I4P)                                 :: title_justify !< Its justification: 0 its own, 1 left, 2 right.
   character(len=:), allocatable                :: point_tc  !< Color of the character points (`tc`).
   type(font_object)                            :: item_font !< Font of the item's labels (`font "..."`).
   character(len=2)                             :: ellipse_units !< Units of the ellipse diameters (`units xy|xx|yy`).
   logical                                      :: rotate_var !< Labels rotated by a using field (`rotate variable`).
   logical                                      :: polar_base !< The base is a polar `r=V`.
   real(R8P),        allocatable                :: label_rotations(:) !< Their rotations [deg].
   real(R8P)                                    :: title_xy(2) !< That position [screen fractions].
   character(len=9)                             :: item_head_system !< System of the head length.
   logical                                      :: item_head_fixed !< The sized heads keep their size (`fixed`).
   character(len=:), allocatable                :: curve     !< Filled curve option words.
   logical                                      :: keyed     !< The label column is `key(N)`, row names.
   real(R8P),        allocatable                :: at_x      !< Position of a parallel axis (`at X`).
   character(len=:), allocatable                :: label_opts !< Option words of labels.
   character(len=:), allocatable                :: group_fs  !< Fill of the histograms of a group (`newhistogram fs`).
   logical                                      :: errorbars !< Histograms with error bars (`set style histogram
                                                             !< errorbars`).
   logical                                      :: columns   !< Column stacked histograms.
   real(R8P),        allocatable                :: arcs(:,:) !< Wedge angles of circles.
   integer(I4P)                                 :: label_col !< Column of `xtic(N)`, 1 for an expression, 0 for none.
   character(len=2)                             :: label_axis !< Axis of the text labels: `x`, `x2`, `y`, `y2`.
   type(expression_object)                      :: label_field !< Field of the text labels (`xtic(...)`, labels).
   logical                                      :: needs_text !< The cell texts are read (`strcol`, labels).
   logical                                      :: time_axis(2) !< Time data on the x and y axes of the item.
   character(len=:), allocatable                :: xlabels(:) !< Text labels of the points.
   integer(I4P)                                 :: label_col2 !< A second tic labels field (`xtic(..):ytic(..)`), 1, or
                                                              !< 0 for none.
   type(expression_object)                      :: label_field2 !< Its field.
   character(len=2)                             :: label_axis2  !< Its axis.
   character(len=:), allocatable                :: labels2(:)   !< Its text labels of the points.
   integer(I4P)                                 :: tic_col  !< `labels` with tic labels (`xticlabels(2)`): the column of
                                                            !< those, as label_col, 0 for none.
   type(expression_object)                      :: tic_field !< Its field.
   character(len=:), allocatable                :: ticlabels(:) !< Its text labels of the points.
   logical                                      :: one_field !< `using` gives one field (before the point number).
   logical                                      :: weight_one !< The single column is x, each point of weight 1.
   logical                                      :: is_matrix !< The item reads a `matrix` file.
   logical                                      :: nonuniform !< A `nonuniform matrix`: x and y in its first row and column.
   type(line_style_object)                      :: line      !< Item line properties.
   real(R8P),        allocatable                :: x(:)      !< Abscissae.
   real(R8P),        allocatable                :: y(:)      !< Ordinates.
   real(R8P),        allocatable                :: values(:,:) !< Values of the `using` fields.
   real(R8P),        allocatable                :: filtered(:,:) !< Filtered values.
   real(R8P),        allocatable                :: xlow(:)   !< Horizontal error bar starts.
   real(R8P),        allocatable                :: xhigh(:)  !< Horizontal error bar ends.
   real(R8P),        allocatable                :: ylow(:)   !< Vertical error bar starts.
   real(R8P),        allocatable                :: yhigh(:)  !< Vertical error bar ends.
   type(expression_object), allocatable         :: fields(:) !< `using` fields, unallocated for default.
   type(expression_object)                      :: point     !< Point number field.
   type(expression_object), allocatable         :: kept(:)   !< Fields kept (`fields = f(fields)` by a temporary: see
                                                             !< `push`).
   integer(I4P)                                 :: ux        !< Default abscissa column.
   integer(I4P)                                 :: uy        !< Default ordinate column.
   integer(I4P)                                 :: ncols     !< Columns of the data's first row, for the default
                                                                !< `using` (0 with a color column).
   integer(I4P)                                 :: nbar      !< Error bar columns.
   integer(I4P)                                 :: set_index !< Dataset, -1 for all.
   integer(I4P)                                 :: every(6)  !< `every` fields.
   integer(I4P)                                 :: skip      !< First lines of the file not read (`skip N`).
   integer(I4P)                                 :: number    !< Integer argument.
   integer(I4P)                                 :: i         !< Token counter.
   integer(I4P)                                 :: head      !< First token of a function.
   logical                                      :: has_title !< Title given (or notitle).
   logical                                      :: is_function !< The item is a function, else a data file.
   logical                                      :: is_head     !< `title columnhead[(N)]`.
   integer(I4P)                                 :: head_column !< Column of `title columnhead(N)`.
   integer(I4P)                                 :: head_piece(2) !< Substring `[i:j]` of that header, 0 for all.
   type(loop_level), allocatable                :: levels(:)   !< `for [...]` clauses of the current item.
   integer(I4P)                                 :: item_start  !< First token of an iterated item.
   logical                                      :: skip_item   !< An iteration without values.
   logical                                      :: polar_ok !< The item can be drawn on a polar panel.
   logical                                      :: headed    !< The first row of each dataset is a header.
   integer(I4P)                                 :: title_column !< Header column titling the item: 0 the y one,
                                                                !< negative for none (gnuplot `title columnhead(N)`).
   character(len=:), allocatable                :: missing   !< Header name found nowhere.
   character(len=:), allocatable                :: dummy     !< Dummy variable of the functions.
   type(expression_object)                      :: table_if  !< `with table if COND`: the condition.
   logical                                      :: auto_title !< The item's title is the automatic one (literal).
   logical                                      :: plain_item !< `noenhanced`: the item's title as it is.
   logical                                      :: has_table_if !< A `with table` condition given.
   logical                                      :: table_md  !< `with table markdown` (foresight).
   integer(I4P)                                 :: nranges   !< Inline ranges read.
   real(R8P)                                    :: uv_inline(2, 2) !< Parametric splot's inline [u] [v] ranges.
   logical                                      :: uv_given(2, 2)  !< Their ends given.
   real(R8P),        allocatable                :: own_range(:,:) !< Sampling range of each function, `plot f(x),
                                                                  !< [A:B] g(x)` (`own_set` the ends given).
   logical,          allocatable                :: own_set(:,:) !< Ends of `own_range` given.
   real(R8P),        allocatable                :: own_base(:) !< `filledcurves y=V` base of each function, NaN if
                                                               !< none.
   real(R8P)                                    :: item_range(2) !< Sampling range of the current item.
   logical                                      :: item_set(2) !< Ends of `item_range` given.
   character(len=:), allocatable                :: item_prefix !< The item's range as written, for its title.
   character(len=:), allocatable                :: item_glued  !< An assignment the item follows without a comma, as
                                                               !< written (`ysum=0 `), for its title.
   character(len=32)                            :: sample_names(2) !< Variables named by the item's sampling ranges.
   real(R8P)                                    :: sample_range(2, 2) !< Ends of the item's sampling ranges.
   logical                                      :: sample_set(2, 2) !< Ends given.
   real(R8P)                                    :: sample_step(2) !< Sampling intervals given, 0 for none.
   integer(I4P)                                 :: nsample   !< Sampling ranges of the item.
   integer(I4P)                                 :: pseudo    !< Pseudo-file: 1 `'+'`, 2 `'++'`, 0 none.
   character(len=:), allocatable                :: sampled   !< Its sample variables.
   character(len=:), allocatable                :: item_dummy !< The dummy variable of the item's function.
   logical                                      :: sample_first !< `plot sample [...] ...`: no plot range.
   character(len=64)                            :: range_names(2) !< splot's dummy variables named by the inline
                                                                  !< ranges (`splot [u=0:1] [v=0:2] ...`), blank if not
                                                                  !< (fixed length: `= ''` on a deferred-length array
                                                                  !< reallocates it to length 0).

   iostat = 0_I4P
   iomsg = ''
   loaded = ''
   loaded_skip = 0_I4P
   range_names = ''
   allocate(functions(0), slots(0), yfunctions(0), own_range(2, 0), own_set(2, 0), own_base(0), sharpens(0))
   if (allocated(self%watches)) deallocate(self%watches)
   allocate(self%watches(0))
   spider_group = 0_I4P
   call self%figure%clear
   self%figure%panels(self%figure%current)%three_d = splot_mode
   if (size(tokens) == 0) then
      call fail('plot: nothing to plot', iostat, iomsg)
      return
   endif
   ! gnuplot's dummy variable is t in polar and parametric modes
   dummy = merge('t', 'x', self%figure%panels(self%figure%current)%polar .or. self%parametric)
   if (len(self%dummy) > 0) dummy = self%dummy
   ! inline ranges, [x] then [y], for this plot only: plot [0:2*pi] [-1:1] sin(x), plot [t=0:1] t**2; after the
   ! `sample` keyword, the first item's sampling ranges
   i = 1_I4P
   nranges = 0_I4P
   uv_inline = 0.0_R8P
   uv_given = .false.
   sample_first = .false.
   if (size(tokens) >= 2) then
      if (tokens(1)%kind == TOKEN_WORD .and. tokens(2)%kind == TOKEN_RANGE) sample_first = tokens(1)%text == 'sample'
   endif
   if (sample_first) i = 2_I4P
   do while (i <= size(tokens, kind=I4P))
      if (sample_first) exit
      ! `sample` after the plot ranges: the first item's sampling range follows (gnuplot's plot [x] [y] sample [t=..])
      if (tokens(i)%kind == TOKEN_WORD .and. tokens(i)%text == 'sample' .and. i < size(tokens, kind=I4P)) then
         if (tokens(i + 1_I4P)%kind == TOKEN_RANGE) then
            i = i + 1_I4P
            exit
         endif
      endif
      if (tokens(i)%kind /= TOKEN_RANGE) exit
      nranges = nranges + 1_I4P
      if (splot_mode .and. self%parametric) then
         ! parametric: [u] [v] [x] [y] [z], as gnuplot
         if (nranges > 5_I4P) then
            call fail('splot: at most five inline ranges, [u], [v], [x], [y] and [z], in parametric mode', iostat, &
                      iomsg)
            return
         endif
         select case (nranges)
         case (1_I4P)
            call inline_range(tokens(i)%text, 5_I4P, dummy, iomsg, iostat, range_names, self, uv_given, uv_inline)
         case (2_I4P)
            call inline_range(tokens(i)%text, 6_I4P, dummy, iomsg, iostat, range_names, self, uv_given, uv_inline)
         case (3_I4P)
            call inline_range(tokens(i)%text, 1_I4P, dummy, iomsg, iostat, range_names, self, uv_given, uv_inline)
         case (4_I4P)
            call inline_range(tokens(i)%text, 2_I4P, dummy, iomsg, iostat, range_names, self, uv_given, uv_inline)
         case default
            call inline_range(tokens(i)%text, 4_I4P, dummy, iomsg, iostat, range_names, self, uv_given, uv_inline)
         endselect
         if (iostat /= 0_I4P) return
         i = i + 1_I4P
         cycle
      elseif (splot_mode) then
         ! [x] [y] [z]
         if (nranges > 3_I4P) then
            call fail('splot: at most three inline ranges, [x], [y] and [z], are supported', iostat, iomsg)
            return
         endif
         call inline_range(tokens(i)%text, merge(4_I4P, nranges, nranges == 3_I4P), dummy, iomsg, iostat, range_names, self, &
               uv_given, uv_inline)
         if (iostat /= 0_I4P) return
         i = i + 1_I4P
         cycle
      endif
      if (nranges > merge(3_I4P, 2_I4P, self%parametric .or. self%figure%panels(self%figure%current)%polar)) then
         if (self%parametric .or. self%figure%panels(self%figure%current)%polar) then
            call fail('plot: at most three inline ranges, [t], [x] and [y], in parametric mode', iostat, iomsg)
         else
            call fail('plot: at most two inline ranges, [x] and [y], are supported', iostat, iomsg)
         endif
         return
      endif
      ! parametric and polar: [t] [x] [y], as gnuplot
      if (self%parametric .or. self%figure%panels(self%figure%current)%polar) then
         call inline_range(tokens(i)%text, merge(3_I4P, nranges - 1_I4P, nranges == 1_I4P), dummy, iomsg, iostat, range_names, &
               self, uv_given, uv_inline)
      else
         call inline_range(tokens(i)%text, nranges, dummy, iomsg, iostat, range_names, self, uv_given, uv_inline)
      endif
      if (iostat /= 0_I4P) return
      i = i + 1_I4P
   enddo
   if (i > size(tokens, kind=I4P)) then
      call fail('plot: nothing to plot', iostat, iomsg)
      return
   endif
   allocate(levels(0))
   do
      ! data file or function; a comma ending the plot ends it, as gnuplot
      if (i > size(tokens, kind=I4P)) then
         if (size(levels) == 0 .and. tokens(size(tokens))%kind == TOKEN_COMMA) exit
         call fail('plot: missing item after ","', iostat, iomsg)
         return
      endif
      ! plot for [...] item: the item parsed again for each value of its clauses
      if (size(levels) == 0) then
         call iteration_start(i, iomsg, iostat, item_start, levels, self, skip_item, tokens)
         if (iostat /= 0_I4P) return
         if (skip_item) then
            ! an empty iteration: no series, as gnuplot
            do while (i <= size(tokens, kind=I4P))
               if (tokens(i)%kind == TOKEN_COMMA) exit
               i = i + 1_I4P
            enddo
            if (i > size(tokens, kind=I4P)) exit
            i = i + 1_I4P
            cycle
         endif
      endif
      ! newspiderplot: the next spider plot items a new group of polygons on the same axes, as gnuplot
      if (tokens(i)%kind == TOKEN_WORD) then
         if (tokens(i)%text == 'newspiderplot') then
            spider_group = spider_group + 1_I4P
            i = i + 1_I4P
            if (i > size(tokens, kind=I4P)) exit
            if (tokens(i)%kind /= TOKEN_COMMA) then
               call fail('plot: newspiderplot takes no options', iostat, iomsg)
               return
            endif
            i = i + 1_I4P
            if (i > size(tokens, kind=I4P)) exit
            cycle
         endif
      endif
      ! newhistogram ["title"] [lt N] [fs FILL] [at X]: the next histograms a new group
      if (tokens(i)%kind == TOKEN_WORD) then
         if (keyword(tokens(i)%text, 'newhistogram', 4_I4P)) then
            call new_histogram(group_fs, i, iomsg, iostat, self, title, tokens)
            if (iostat /= 0_I4P) return
            if (i > size(tokens, kind=I4P)) then
               call fail('plot: newhistogram needs histograms after it', iostat, iomsg)
               return
            endif
            i = i + 1_I4P
            cycle
         endif
      endif
      ! gnuplot: a range before an item after the first is its own sampling range, `*` the axis end
      item_set = .false.
      item_range = 0.0_R8P
      item_prefix = ''
      item_glued = ''
      sample_names = ''
      sample_range = 0.0_R8P
      sample_set = .false.
      sample_step = 0.0_R8P
      nsample = 0_I4P
      ! [min:max], [name=min:max], [name=min:max:step]; two for `'++'` (u then v)
      do while (tokens(i)%kind == TOKEN_RANGE .and. nsample < 2_I4P)
         nsample = nsample + 1_I4P
         item_prefix = item_prefix//'['//tokens(i)%text//'] '
         call sampling_range(tokens(i)%text, nsample, iomsg, iostat, sample_names, sample_range, sample_set, sample_step, self)
         if (iostat /= 0_I4P) return
         i = i + 1_I4P
         if (i > size(tokens, kind=I4P)) then
            call fail('plot: missing item after "'//trim(item_prefix)//'"', iostat, iomsg)
            return
         endif
      enddo
      item_set = sample_set(:, 1)
      item_range = sample_range(:, 1)
      item_dummy = dummy
      if (len_trim(sample_names(1)) > 0) item_dummy = trim(sample_names(1))
      ! gnuplot: an item may be an assignment or a function definition, done in its turn (`plot s=.1, c(t), s=.3,
      ! c(t)`): the functions after it are compiled with it
      if (tokens(i)%kind == TOKEN_WORD) then
         block
            integer(I4P)                  :: last    !< Last token of the item.
            character(len=:), allocatable :: message !< Assignment error.
            integer(I4P)                  :: status  !< Assignment status.

            last = i
            do while (last < size(tokens, kind=I4P))
               if (tokens(last + 1_I4P)%kind == TOKEN_COMMA) exit
               last = last + 1_I4P
            enddo
            ! an assignment the item follows without a comma, gnuplot's `plot ysum=0 '' using ...`
            if (expression_end(tokens, i) < last) then
               if (index(text(tokens(i)%first:tokens(expression_end(tokens, i))%last), '=') > 0 .and. &
                   tokens(expression_end(tokens, i) + 1_I4P)%kind /= TOKEN_RANGE) then
                  if (self%assignment(text(tokens(i)%first:tokens(expression_end(tokens, i))%last), status, &
                                      message)) then
                     if (status /= 0_I4P) then
                        call fail('plot: '//message, iostat, iomsg)
                        return
                     endif
                     item_glued = text(tokens(i)%first:tokens(expression_end(tokens, i))%last)//' '
                     i = expression_end(tokens, i) + 1_I4P
                     last = i - 1_I4P
                  endif
               endif
            endif
            if (last < i) then
               continue
            elseif (index(text(tokens(i)%first:tokens(last)%last), '=') > 0) then
               if (self%assignment(text(tokens(i)%first:tokens(last)%last), status, message)) then
                  if (status /= 0_I4P) then
                     call fail('plot: '//message, iostat, iomsg)
                     return
                  endif
                  i = last + 1_I4P
                  ! gnuplot: definitions before an iterated item are its own, run on each pass (`for [i=1:3] k = r[i],
                  ! f(x, k)`): the item after them is still iterated
                  if (size(levels) > 0 .and. i < size(tokens, kind=I4P)) then
                     i = i + 1_I4P
                     cycle
                  endif
                  if (size(levels) > 0) then
                     if (next_values(iomsg, iostat, levels, self)) then
                        i = item_start
                        cycle
                     endif
                     call iteration_end(levels, self)
                  endif
                  if (i > size(tokens, kind=I4P)) exit
                  i = i + 1_I4P
                  cycle
               endif
            endif
         endblock
      endif
      item_first = i
      is_function = tokens(i)%kind == TOKEN_WORD
      keyentry = .false.
      keyentry_blank = .false.
      keyentry_text = ''
      quote = ' '
      ! a word joined to strings or substrings is a string expression, a file name: d[1:3] . "x.dat"
      if (is_function) is_function = all(tokens(i:expression_end(tokens, i))%kind == TOKEN_WORD)
      if (tokens(i)%kind == TOKEN_RANGE) then
         call fail('plot: one sampling range per item, found "['//tokens(i)%text//']"', iostat, iomsg)
         return
      elseif (tokens(i)%kind == TOKEN_COMMA) then
         call fail('plot: missing item before ","', iostat, iomsg)
         return
      elseif ((is_datablock(tokens(i)%text) .or. self%symbols%is_array(tokens(i)%text)) .and. &
              tokens(i)%kind == TOKEN_WORD) then
         is_function = .false.
         file = tokens(i)%text
         written = file
         self%previous_file = file
      elseif (is_function .and. tokens(i)%text == 'keyentry') then
         ! gnuplot 6.0's keyentry: a key entry only, no point; the function NaN, untitled unless titled
         is_function = .true.
         written = 'NaN'
         keyentry = .true.
         ! `keyentry "text"`: the text the sample, a label (gnuplot 6.0's keyentry.dem)
         if (i < size(tokens, kind=I4P)) then
            if (tokens(i + 1_I4P)%kind == TOKEN_STRING) then
               i = i + 1_I4P
               keyentry_text = tokens(i)%text
            endif
         endif
         ! its own function (a keyentry first in the plot has no other)
         call func%compile(written, iostat, iomsg)
         if (iostat /= 0_I4P) return
      elseif (is_function) then
         ! the expression runs up to the first item option: blanks may separate its words, `x * 2`
         head = i
         do while (i < size(tokens, kind=I4P))
            ! the range of `sum [i=a:b] term` is the sum's
            if (tokens(i + 1_I4P)%kind == TOKEN_RANGE .and. sum_head(tokens(i))) then
               i = i + 1_I4P
               cycle
            endif
            if (tokens(i + 1_I4P)%kind /= TOKEN_WORD) exit
            if (is_item_option(tokens(i + 1_I4P)%text)) exit
            i = i + 1_I4P
         enddo
         written = text(tokens(head)%first:tokens(i)%last)
         ! a constant string expression is a data file name, as gnuplot's `plot name u 1:2`
         block
            character(len=:), allocatable :: value     !< Constant value.
            character(len=:), allocatable :: message   !< Not a constant.
            integer(I4P)                  :: status    !< Constant status.
            logical                       :: is_string !< A string.

            call self%symbols%text_of(written, value, is_string, status, message, &
                                      degrees=self%figure%panels(self%figure%current)%degrees, host=self)
            if (status == 0_I4P .and. is_string) then
               is_function = .false.
               file = value
            endif
         endblock
         if (is_function .and. splot_mode) then
            ! a function of x and y, read as the third field of its sampled grid (function_rows); in parametric mode
            ! three, x(u,v), y(u,v), z(u,v), the fields of its u, v grid
            para_fields = ''
            if (self%parametric) then
               block
                  integer(I4P)                  :: part  !< Function counter.
                  integer(I4P)                  :: first !< First token of a function.
                  character(len=:), allocatable :: f     !< The functions as fields.

                  f = '('//written//')'
                  do part = 2_I4P, 3_I4P
                     if (i + 2_I4P > size(tokens, kind=I4P)) then
                        call fail('splot: parametric function not fully specified: x(u,v), y(u,v), z(u,v) expected', &
                                  iostat, iomsg)
                        return
                     endif
                     if (tokens(i + 1_I4P)%kind /= TOKEN_COMMA) then
                        call fail('splot: parametric function not fully specified: x(u,v), y(u,v), z(u,v) expected', &
                                  iostat, iomsg)
                        return
                     endif
                     i = i + 2_I4P
                     first = i
                     do while (i < size(tokens, kind=I4P))
                        if (tokens(i + 1_I4P)%kind /= TOKEN_WORD) exit
                        if (is_item_option(tokens(i + 1_I4P)%text)) exit
                        i = i + 1_I4P
                     enddo
                     f = f//':('//text(tokens(first)%first:tokens(i)%last)//')'
                  enddo
                  written = text(tokens(head)%first:tokens(i)%last)
                  para_fields = f
               endblock
            endif
         elseif (is_function) then
            associate(panel => self%figure%panels(self%figure%current))
               call func%compile(written, iostat, iomsg, variable=item_dummy, degrees=panel%degrees, &
                                 symbols=self%symbols)
            endassociate
            if (iostat /= 0_I4P) then
               iomsg = 'plot: '//iomsg
               return
            endif
            if (self%parametric) then
               ! gnuplot `set parametric`: the item is a pair x(t), y(t), its options after the second
               block
                  integer(I4P)                  :: head2    !< First token of y(t).
                  character(len=:), allocatable :: written2 !< y(t) as written.

                  if (i + 2_I4P > size(tokens, kind=I4P)) then
                     call fail('plot: parametric function not fully specified: x(t), y(t) expected', iostat, iomsg)
                     return
                  endif
                  if (tokens(i + 1_I4P)%kind /= TOKEN_COMMA) then
                     call fail('plot: parametric function not fully specified: x(t), y(t) expected', iostat, iomsg)
                     return
                  endif
                  i = i + 2_I4P
                  head2 = i
                  do while (i < size(tokens, kind=I4P))
                     if (tokens(i + 1_I4P)%kind == TOKEN_RANGE .and. sum_head(tokens(i))) then
                        i = i + 1_I4P
                        cycle
                     endif
                     if (tokens(i + 1_I4P)%kind /= TOKEN_WORD) exit
                     if (is_item_option(tokens(i + 1_I4P)%text)) exit
                     i = i + 1_I4P
                  enddo
                  written2 = text(tokens(head2)%first:tokens(i)%last)
                  associate(panel => self%figure%panels(self%figure%current))
                     call yfunc%compile(written2, iostat, iomsg, variable=item_dummy, degrees=panel%degrees, &
                                        symbols=self%symbols)
                  endassociate
                  if (iostat /= 0_I4P) then
                     iomsg = 'plot: '//iomsg
                     return
                  endif
                  written = written//', '//written2
               endblock
            endif
         else
            if (len(file) == 0) file = self%previous_file
            if (len(file) == 0) then
               call fail('plot: '''' needs a previous data file', iostat, iomsg)
               return
            endif
            self%previous_file = file
         endif
      elseif (expression_end(tokens, i) > i) then
         ! a string expression as the file name: "run".i.".dat"
         head = i
         if (.not. string_expression(self, tokens, i, file, iostat, iomsg)) then
            iomsg = 'plot: '//iomsg
            return
         endif
         written = text(tokens(head)%first:tokens(i)%last)
         if (len(file) == 0) file = self%previous_file
         if (len(file) == 0) then
            call fail('plot: '''' needs a previous data file', iostat, iomsg)
            return
         endif
         self%previous_file = file
      else
         file = tokens(i)%text
         written = file
         quote = tokens(i)%quote
         if (len(file) == 0) file = self%previous_file
         if (len(file) == 0) then
            call fail('plot: '''' needs a previous data file', iostat, iomsg)
            return
         endif
         self%previous_file = file
      endif
      ! gnuplot's pseudo-files: '+' samples a variable (column 1), '++' a grid of two (columns 1 and 2)
      pseudo = 0_I4P
      sampled = ''
      if (.not. is_function .and. quote /= ' ') then
         if (file == '+' .or. file == '++') pseudo = len(file, kind=I4P)
      endif
      if (pseudo == 1_I4P) then
         sampled = dummy
         if (len_trim(sample_names(1)) > 0) sampled = trim(sample_names(1))
      elseif (pseudo == 2_I4P) then
         ! the splot's dummy variables (gnuplot's c_dummy_var): x and y, u and v in parametric mode, or `set dummy`'s
         sampled = trim(merge('u v', 'x y', self%parametric))
         if (len_trim(self%dummies) > 0) then
            block
               character(len=64) :: names(2) !< The first two names of `set dummy`.
               integer(I4P)      :: status   !< Read status.

               names = ''
               read(self%dummies, *, iostat=status) names
               if (len_trim(names(2)) > 0) then
                  sampled = trim(names(1))//' '//trim(names(2))
               else
                  sampled = trim(adjustl(self%dummies))//sampled(index(sampled, ' '):)
               endif
            endblock
         endif
         if (len_trim(sample_names(1)) > 0) sampled = trim(sample_names(1))//sampled(index(sampled, ' '):)
         if (len_trim(sample_names(2)) > 0) sampled = sampled(1:index(sampled, ' '))//trim(sample_names(2))
      endif
      if (nsample == 2_I4P .and. pseudo /= 2_I4P) then
         call fail('plot: two sampling ranges apply to the ''++'' pseudo-file only', iostat, iomsg)
         return
      endif
      if (is_function .and. sample_step(1) /= 0.0_R8P) then
         call fail('plot: a sampling interval applies to the ''+'' and ''++'' pseudo-files, not to functions', &
                   iostat, iomsg)
         return
      endif
      if (len(item_prefix) > 0 .and. .not. is_function .and. pseudo == 0_I4P) then
         write(error_unit, '(A)') 'foresight: warning: ignoring sample range in non-sampled data plot'
         item_set = .false.
      endif
      ! modifiers
      if (allocated(fields)) deallocate(fields)
      spec = ''
      using = 'using'
      label_col = 0_I4P
      label_col2 = 0_I4P
      tic_col = 0_I4P
      label_axis = 'x'
      is_matrix = .false.
      nonuniform = .false.
      set_index = -1_I4P
      every = [1_I4P, 1_I4P, 0_I4P, 0_I4P, -1_I4P, -1_I4P]
      skip = 0_I4P
      with = self%data_style
      if (is_function) with = self%function_style
      with_given = .false.
      cfill = .false.
      zerr = .false.
      has_table_if = .false.
      table_md = .false.
      has_title = .false.
      auto_title = .false.
      plain_item = .false.
      title = ''
      ! a keyentry of a text: its sample the text with the label options, titled blank unless titled (gnuplot's)
      if (len(keyentry_text) > 0) then
         title = ' '
         has_title = .true.
      endif
      title_column = -1_I4P
      head_piece = 0_I4P
      axes = 'x1y1'
      filter = ''
      smooth3d = ''
      bandwidth = 0.0_R8P
      binned = .false.
      nbins = self%samples
      binrange = 0.0_R8P
      binwidth = -1.0_R8P
      binavg = .false.
      lcvar = .false.
      box_lcvar = .false.
      item_lt = 0_I4P
      item_noauto = .false.
      item_smooth = .false.
      item_uncounted = .false.
      if (allocated(format)) deallocate(format)
      if (allocated(hole)) deallocate(hole)
      if (allocated(whisker)) deallocate(whisker)
      heads = ''
      arrow_var = .false.
      sharpen_item = .false.
      hull = 0_I4P
      hull_expand = 0.0_R8P
      surface_item = .false.
      ps_var = .false.
      pt_var = .false.
      zsort_item = .false.
      hypertext = .false.
      if (allocated(point_sizes)) deallocate(point_sizes)
      if (allocated(point_types)) deallocate(point_types)
      band_smooth = .false.
      polar_base = .false.
      rotate_var = .false.
      ellipse_units = 'xy'
      if (allocated(point_tc)) deallocate(point_tc)
      item_font = font_object()
      title_at = 0_I4P
      title_justify = 0_I4P
      title_xy = 0.0_R8P
      item_head = 0.0_R8P
      item_head_fixed = .false.
      item_head_system = 'first'
      label_opts = ''
      curve = ''
      keyed = .false.
      if (allocated(at_x)) deallocate(at_x)
      if (allocated(gauge_scale)) deallocate(gauge_scale)
      cells = 0_I4P
      rose_linear = .false.
      if (allocated(fs)) deallocate(fs)
      if (allocated(fill_rgb)) deallocate(fill_rgb)
      head_skipped = .false.
      if (allocated(base)) deallocate(base)
      shaping = ''
      line = line_style_object()
      title_to = i
      other_seen = .false.
      item_nocontours = .false.
      item_nohidden = .false.
      item_contour_labels = .false.
      item_nosurface = .false.
      item_nogrid = .false.
      item_mask = .false.
      i = i + 1_I4P
      do while (i <= size(tokens, kind=I4P))
         if (tokens(i)%kind == TOKEN_COMMA) exit
         word = tokens(i)%text
         option_word = word
         if (tokens(i)%kind /= TOKEN_WORD) then
            call fail('plot: unexpected "'//word//'"', iostat, iomsg)
            return
         endif
         ! the next token, read here and not by internal functions in the conditions below: nvfortran 26.9 -O2 inlined
         ! those and read the token counter stale (`index "name"` misparsed, bug 24)
         string_next = .false.
         at_next = .false.
         if (i < size(tokens, kind=I4P)) then
            string_next = tokens(i + 1_I4P)%kind == TOKEN_STRING
            at_next = tokens(i + 1_I4P)%kind == TOKEN_WORD .and. tokens(i + 1_I4P)%text == 'at'
         endif
         if (is_function .and. (keyword(word, 'using', 1_I4P) .or. keyword(word, 'index', 1_I4P) .or. &
                                keyword(word, 'every', 2_I4P))) then
            call fail('plot: "'//word//'" applies to data files, not to the function "'//written//'"', iostat, iomsg)
            return
         elseif (word == 'watch') then
            ! gnuplot 6.0's watchpoints: `watch x=V`, `y=V`, `z=V` on lines; `watch mouse` (interactive) ignored
            if (.not. watch_option(i, iomsg, iostat, self, tokens)) return
         elseif (keyword(word, 'using', 1_I4P)) then
            using = word
            ! a header name alone, quoted (`using "Denmark"`), as gnuplot
            if (i < size(tokens, kind=I4P)) then
               if (tokens(i + 1_I4P)%kind == TOKEN_STRING) then
                  i = i + 1_I4P
                  spec = '"'//tokens(i)%text//'"'
               elseif (.not. next_word(tokens, i, spec, iostat, iomsg)) then
                  return
               endif
            elseif (.not. next_word(tokens, i, spec, iostat, iomsg)) then
               return
            endif
            ! a spec broken after a colon (`using 2:1:\` and the next line), or written with blanks around its colons
            ! (`using (T(2)) : ($0) : 1`): its fields joined, as gnuplot
            do while (i < size(tokens, kind=I4P))
               if (tokens(i + 1_I4P)%kind /= TOKEN_WORD) exit
               if (spec(len(spec):len(spec)) /= ':' .and. tokens(i + 1_I4P)%text(1:1) /= ':') exit
               i = i + 1_I4P
               spec = spec//tokens(i)%text
            enddo
            ! gnuplot's data format after the spec, `using 1:2:3 "%lf %lf %lf"`: blank separated numeric conversions
            ! read the columns as foresight does (other formats are refused)
            if (i < size(tokens, kind=I4P)) then
               if (tokens(i + 1_I4P)%kind == TOKEN_STRING) then
                  i = i + 1_I4P
                  if (.not. plain_data_format(tokens(i)%text)) then
                     call fail('plot: a using format of blank separated %lf, %f, %le, %e, %g conversions is '// &
                               'supported, not "'//tokens(i)%text//'"', iostat, iomsg)
                     return
                  endif
               endif
            endif
            call split_xtic(spec, label_col, iostat, iomsg, keyed, label_field, label_axis, self)
            if (iostat /= 0_I4P) return
            if (label_col > 0_I4P .and. .not. keyed) then
               ! tic labels on two axes, `using 1:2:xtic(""):ytic("")` (the rug plot), as gnuplot
               block
                  logical :: keyed2 !< A key(N) field.

                  call split_xtic(spec, label_col2, iostat, iomsg, keyed2, label_field2, label_axis2, self)
                  if (iostat /= 0_I4P) return
                  if (label_col2 > 0_I4P .and. (keyed2 .or. label_axis2 == label_axis)) then
                     call fail('plot: two tic labels fields need two axes, xtic(..):ytic(..)', iostat, iomsg)
                     return
                  endif
               endblock
            endif
            if (pseudo > 0_I4P) then
               call parse_using(spec, fields, iostat, iomsg, self%figure%panels(self%figure%current)%degrees, &
                                self%symbols, sampled=sampled, host=self)
            else
               call parse_using(spec, fields, iostat, iomsg, self%figure%panels(self%figure%current)%degrees, &
                                self%symbols, host=self)
            endif
            if (iostat /= 0_I4P) return
         elseif (keyword(word, 'matrix', 3_I4P) .or. keyword(word, 'nonuniform', 4_I4P)) then
            if (is_function) then
               call fail('plot: matrix applies to data files, not to the function "'//written//'"', iostat, iomsg)
               return
            endif
            ! gnuplot `nonuniform matrix`: the first row the x values, the first column the y ones
            if (keyword(word, 'nonuniform', 4_I4P)) then
               if (.not. next_word(tokens, i, word, iostat, iomsg)) return
               if (.not. keyword(word, 'matrix', 3_I4P)) then
                  call fail('plot: nonuniform matrix expected', iostat, iomsg)
                  return
               endif
               nonuniform = .true.
            endif
            is_matrix = .true.
         elseif (keyword(word, 'index', 1_I4P) .and. string_next) then
            ! gnuplot `index "name"`: the dataset after the comment line starting with the name
            i = i + 1_I4P
            set_index = named_index(tokens(i)%text, file, iomsg, iostat, self)
            if (iostat /= 0_I4P) return
         elseif (keyword(word, 'index', 1_I4P)) then
            if (.not. next_integer(tokens, i, set_index, iostat, iomsg, self%symbols, host=self)) return
         elseif (keyword(word, 'every', 2_I4P)) then
            if (.not. next_word(tokens, i, word, iostat, iomsg)) return
            call parse_every(word, every, iostat, iomsg, self%symbols, host=self)
            if (iostat /= 0_I4P) return
         elseif (word == 'skip') then
            ! gnuplot's `skip N`: the first N lines of the file not read
            if (is_function) then
               call fail('plot: "skip" applies to data files, not to the function "'//written//'"', iostat, iomsg)
               return
            endif
            if (.not. next_integer(tokens, i, skip, iostat, iomsg, self%symbols, host=self)) return
         elseif (keyword(word, 'with', 1_I4P)) then
            if (.not. next_word(tokens, i, word, iostat, iomsg)) return
            with = canonical_style(word)
            ! splot's `with contourfill`: a pm3d surface in z slices (gnuplot's CONTOURFILL)
            cfill = splot_mode .and. word == 'contourfill'
            if (cfill) with = 'pm3d'
            ! splot's `with zerrorfill`: a line with its z errors filled (gnuplot's ZERRORFILL)
            zerr = splot_mode .and. keyword(word, 'zerrorfill', 6_I4P)
            if (zerr) with = 'lines'
            with_given = .true.
            if (len(with) == 0) then
               call fail('plot: unsupported style "'//word//'" (supported: '//STYLE_NAMES//')', iostat, iomsg)
               return
            endif
            ! splot's `with surface`: gnuplot's surface grid, the mesh lines; its error bar styles points (gnuplot's
            ! "ignored; treat like points")
            if (splot_mode .and. with == 'surface') with = 'lines'
            if (splot_mode .and. is_word(with, 'yerrorbars xerrorbars xyerrorbars yerrorlines xerrorlines '// &
                                           'xyerrorlines boxxyerror boxerrorbars')) with = 'points'
            if (with == 'table') then
               if (.not. self%table) then
                  call fail("plot: 'with table' requires a previous 'set table'", iostat, iomsg)
                  return
               endif
               ! `markdown` (foresight): a Markdown pipe table
               if (i < size(tokens, kind=I4P)) then
                  if (tokens(i + 1_I4P)%kind == TOKEN_WORD .and. tokens(i + 1_I4P)%text == 'markdown') then
                     table_md = .true.
                     i = i + 1_I4P
                  endif
               endif
               ! if CONDITION, up to the end of the item: the rows written
               if (i < size(tokens, kind=I4P)) then
                  if (tokens(i + 1_I4P)%kind == TOKEN_WORD .and. tokens(i + 1_I4P)%text == 'if') then
                     i = i + 2_I4P
                     if (i > size(tokens, kind=I4P)) then
                        call fail('plot: with table if needs a condition', iostat, iomsg)
                        return
                     endif
                     head = i
                     do while (i < size(tokens, kind=I4P))
                        if (tokens(i + 1_I4P)%kind == TOKEN_COMMA) exit
                        i = i + 1_I4P
                     enddo
                     call table_if%compile(text(tokens(head)%first:tokens(i)%last), iostat, iomsg, &
                                           degrees=self%figure%panels(self%figure%current)%degrees, &
                                           symbols=self%symbols)
                     if (iostat /= 0_I4P) then
                        iomsg = 'plot: with table if: '//iomsg
                        return
                     endif
                     has_table_if = .true.
                  endif
               endif
            endif
            ! keyentry of another style: its key sample only, a filled box for the filled styles, a line and points for
            ! the error lines, else a line (the panel charts have no key entries of their own)
            if (keyentry .and. .not. function_drawable(with) .and. with /= 'table') then
               if (with == 'spiderplot') then
                  ! a key entry of the spider plot group: no axis (spider_key)
                  continue
               elseif (is_word(with, 'parallelaxes pie radar rose gauge readout')) then
                  call fail('plot: keyentry with '//with//' is not supported', iostat, iomsg)
                  return
               elseif (is_word(with, 'polygons circles ellipses boxplot candlesticks boxxyerror boxerrorbars '// &
                               'histograms sectors')) then
                  with = 'filledcurves'
               elseif (is_word(with, 'xerrorlines yerrorlines xyerrorlines')) then
                  with = 'linespoints'
               elseif (with == 'labels') then
                  ! no sample, as gnuplot 6.0
                  with = 'lines'
                  keyentry_blank = .true.
               else
                  with = 'lines'
               endif
            endif
            ! splot's function `with labels`, or data without a text field (`using 1`, `using 1:2:3`), and `set
            ! contour`: the labels of its contour lines alone (gnuplot's cntr3d_labels), its surface not drawn
            if (splot_mode .and. with == 'labels' .and. self%figure%panels(self%figure%current)%contour%on) then
               contour_texts = is_function
               if (.not. contour_texts .and. len(spec) > 0) contour_texts = word_count(replace_colons(spec)) < 4_I4P
               if (contour_texts) then
                  with = 'lines'
                  item_nosurface = .true.
                  item_contour_labels = .true.
               endif
            endif
            if (is_function .and. .not. function_drawable(with) .and. with /= 'table' .and. &
                .not. (keyentry .and. with == 'spiderplot')) then
               call fail('plot: a function is drawn with '//FUNCTION_STYLES//', not '//with, iostat, iomsg)
               return
            endif
            if (with == 'gauge') then
               do while (i < size(tokens, kind=I4P))
                  if (tokens(i + 1_I4P)%text == 'range') then
                     i = i + 2_I4P
                     if (i > size(tokens, kind=I4P)) then
                        call fail('plot: gauge range needs [A:B]', iostat, iomsg)
                        return
                     endif
                     if (.not. gauge_range(tokens(i), gauge_scale, iomsg, iostat)) return
                  elseif (tokens(i + 1_I4P)%text == 'segments') then
                     i = i + 1_I4P
                     if (.not. next_integer(tokens, i, cells, iostat, iomsg)) return
                     if (cells < 1_I4P .or. cells > 1000_I4P) then
                        call fail('plot: gauge segments takes 1 to 1000 cells', iostat, iomsg)
                        return
                     endif
                  else
                     exit
                  endif
               enddo
            endif
            if (with == 'vectors' .or. with == 'arrows') then
               ! arrow style words right after the style, as gnuplot: heads, fills, `size [SYS] L,A[,B]`, `fixed`,
               ! `as|arrowstyle N`
               do while (i < size(tokens, kind=I4P))
                  word = tokens(i + 1_I4P)%text
                  if (is_word(word, 'head heads nohead backhead filled empty nofilled')) then
                     i = i + 1_I4P
                     heads = heads//' '//word
                  elseif (word == 'noborder') then
                     i = i + 1_I4P
                     heads = heads//' filled'
                  elseif (word == 'fixed') then
                     ! the sized heads keep their size on short arrows (gnuplot's)
                     i = i + 1_I4P
                     item_head_fixed = .true.
                  elseif (word == 'size') then
                     i = i + 1_I4P
                     if (.not. head_size_option(i, iomsg, iostat, item_head, item_head_system, self, tokens)) return
                  elseif (word == 'as' .or. keyword(word, 'arrowstyle', 6_I4P)) then
                     i = i + 1_I4P
                     if (.not. item_arrow_style()) return
                  else
                     exit
                  endif
               enddo
            endif
            if ((with == 'ellipses' .or. with == 'sectors') .and. i < size(tokens, kind=I4P)) then
               if (tokens(i + 1_I4P)%text == 'units') then
                  i = i + 2_I4P
                  if (i > size(tokens, kind=I4P)) then
                     call fail('plot: '//with//' units xy expected', iostat, iomsg)
                     return
                  endif
                  if (.not. is_word(tokens(i)%text, 'xy xx yy')) then
                     call fail('plot: '//with//' take units xy, xx or yy (the axes of the two diameters)', iostat, iomsg)
                     return
                  endif
                  ellipse_units = tokens(i)%text
               endif
            endif
            if (with == 'rose' .and. i < size(tokens, kind=I4P)) then
               if (tokens(i + 1_I4P)%text == 'linear') then
                  i = i + 1_I4P
                  rose_linear = .true.
               endif
            endif
            if (with == 'pie' .and. i < size(tokens, kind=I4P)) then
               if (tokens(i + 1_I4P)%text == 'donut') then
                  i = i + 1_I4P
                  allocate(hole)
                  if (.not. next_number(hole)) return
                  if (hole < 0.0_R8P .or. hole >= 1.0_R8P) then
                     call fail('plot: pie donut F needs a hole fraction from 0 to below 1', iostat, iomsg)
                     return
                  endif
               endif
            endif
            if (with == 'filledcurves' .and. i < size(tokens, kind=I4P)) then
               ! the fill options: closed (the default), x1, x2, y=V (y1=V), xy=X,Y, above, below
               do while (i < size(tokens, kind=I4P))
                  if (tokens(i + 1_I4P)%kind /= TOKEN_WORD) exit
                  word = tokens(i + 1_I4P)%text
                  if (is_word(word, 'closed x1 x2 above below y1 y2 y')) then
                     i = i + 1_I4P
                     curve = curve//' '//word
                  elseif (index(word, 'x=') == 1 .or. index(word, 'x1=') == 1 .or. index(word, 'x2=') == 1) then
                     ! to the vertical line x = V
                     i = i + 1_I4P
                     block
                        real(R8P) :: v !< The line.

                        if (.not. to_number(word(index(word, '=') + 1:), v)) then
                           call fail('plot: filledcurves '//word(1:index(word, '='))//'V needs a number, found "'// &
                                     word//'"', iostat, iomsg)
                           return
                        endif
                     endblock
                     curve = curve//' '//word
                  elseif (index(word, 'y=') == 1 .or. index(word, 'y1=') == 1 .or. index(word, 'y2=') == 1) then
                     i = i + 1_I4P
                     allocate(base)
                     if (.not. to_number(word(index(word, '=') + 1:), base)) then
                        call fail('plot: filledcurves y=V needs a number, found "'//word//'"', iostat, iomsg)
                        return
                     endif
                  elseif (index(word, 'xy=') == 1) then
                     ! xy=X,Y: the comma is a token of its own
                     if (i + 3_I4P > size(tokens, kind=I4P)) then
                        call fail('plot: filledcurves xy=X,Y expected', iostat, iomsg)
                        return
                     endif
                     if (tokens(i + 2_I4P)%kind /= TOKEN_COMMA) then
                        call fail('plot: filledcurves xy=X,Y expected', iostat, iomsg)
                        return
                     endif
                     curve = curve//' '//word//','//tokens(i + 3_I4P)%text
                     i = i + 3_I4P
                  elseif (index(word, 'r=') == 1) then
                     ! gnuplot's polar `r=V`: the band to the circle of radius V
                     if (.not. self%figure%panels(self%figure%current)%polar) then
                        call fail('plot: filledcurves r=V applies to polar plots', iostat, iomsg)
                        return
                     endif
                     i = i + 1_I4P
                     allocate(base)
                     if (.not. to_number(word(3:), base)) then
                        call fail('plot: filledcurves r=V needs a number, found "'//word//'"', iostat, iomsg)
                        return
                     endif
                     polar_base = .true.
                  elseif (word == 'r') then
                     call fail('plot: filledcurves r=V expected (the radius of the circle)', iostat, iomsg)
                     return
                  else
                     exit
                  endif
               enddo
            endif
         elseif (word == 'bins' .or. index(word, 'bins=') == 1 .or. word == 'binrange' .or. &
                 index(word, 'binwidth') == 1 .or. index(word, 'binval') == 1) then
            if (.not. bins_option()) return
         elseif (keyword(word, 'smooth', 1_I4P)) then
            if (.not. next_word(tokens, i, filter, iostat, iomsg)) return
            ! gnuplot: smooth bins is the filter bins, its options after it
            if (filter == 'bins' .or. index(filter, 'bins=') == 1) then
               filter = ''
               word = tokens(i)%text
               if (.not. bins_option()) return
               i = i + 1_I4P
               cycle
            endif
            ! gnuplot's deprecated `smooth convexhull`: `convexhull smooth path`
            if (gnuplot_abbreviates(filter, 'convex$hull')) then
               filter = 'path'
               hull = 1_I4P
            endif
            ! `smooth zsort`: the zsort filter (gnuplot 6.0)
            if (gnuplot_abbreviates(filter, 'z$sort')) then
               zsort_item = .true.
               filter = ''
               i = i + 1_I4P
               cycle
            endif
            filter = smooth_name(filter)
            if (.not. (is_word(filter, SMOOTH_MODES) .or. is_word(filter, CURVE_MODES) .or. filter == 'path')) then
               call fail('plot: unsupported smooth "'//filter//'" (supported: '//SMOOTH_MODES//' '//CURVE_MODES// &
                         ' path)', iostat, iomsg)
               return
            endif
            ! smooth kdensity bandwidth B
            if (filter == 'kdensity' .and. i < size(tokens, kind=I4P)) then
               if (keyword(tokens(i + 1_I4P)%text, 'bandwidth', 3_I4P)) then
                  i = i + 1_I4P
                  if (.not. next_number(bandwidth)) return
               endif
            endif
            if (is_function) then
               call fail('plot: smooth applies to data files, not to the function "'//written//'"', iostat, iomsg)
               return
            endif
         elseif (word == 'fs' .or. word == 'fill' .or. keyword(word, 'fillstyle', 5_I4P)) then
            call fill_words(fs, i, iomsg, iostat, tokens)
            if (iostat /= 0_I4P) return
         elseif ((word == 'fc' .or. keyword(word, 'fillcolor', 5_I4P)) .and. i < size(tokens, kind=I4P) .and. &
                 is_word(tokens(min(i + 1_I4P, size(tokens, kind=I4P)))%text, 'ls linestyle')) then
            ! `fc ls N`: the fill in the color of line style N (gnuplot's pm3d fc linestyle, its top side)
            i = i + 1_I4P
            block
               real(R8P)               :: v     !< Style number.
               type(line_style_object) :: probe !< The style.

               if (.not. next_real(tokens, i, v, iostat, iomsg, self%symbols, host=self)) then
                  iomsg = 'plot: fc ls: '//iomsg
                  return
               endif
               call apply_line_style(self%line_styles, nint(v, I4P), probe, &
                                     self%figure%panels(self%figure%current)%linecolors)
               if (allocated(probe%lc)) then
                  if (index(probe%lc, '*') /= 1) fill_rgb = probe%lc
               endif
            endblock
         elseif ((word == 'fc' .or. keyword(word, 'fillcolor', 5_I4P)) .and. i < size(tokens, kind=I4P) .and. &
                 is_word(tokens(min(i + 1_I4P, size(tokens, kind=I4P)))%text, 'lt linetype')) then
            ! `fc lt N`: the fill in the color of linetype N (gnuplot's)
            i = i + 1_I4P
            block
               type(token_object), allocatable :: copy(:) !< Tokens, `lt` for the word.
               type(line_style_object)         :: probe   !< The linetype.

               copy = tokens
               copy(i)%text = 'lt'
               if (.not. line_option(copy, i, probe, iostat, iomsg, &
                                     self%figure%panels(self%figure%current)%linecolors, self%symbols, host=self, &
                                           dash_patterns=self%figure%dashes)) then
                  iomsg = 'plot: fc lt: '//iomsg
                  return
               endif
               if (allocated(probe%lc)) then
                  if (index(probe%lc, '*') /= 1) fill_rgb = probe%lc
               endif
            endblock
         elseif (word == 'fc' .or. keyword(word, 'fillcolor', 5_I4P)) then
            ! the fill color, gnuplot's: read as a line color, the line keeps its own
            block
               type(token_object), allocatable :: copy(:)  !< Tokens, `lc` for the word.
               type(line_style_object)         :: probe    !< Color read.

               copy = tokens
               copy(i)%text = 'lc'
               if (.not. line_option(copy, i, probe, iostat, iomsg, &
                                     self%figure%panels(self%figure%current)%linecolors, self%symbols, host=self, &
                                           dash_patterns=self%figure%dashes)) then
                  iomsg = 'plot: fc: '//iomsg
                  return
               endif
               if (allocated(probe%lc)) then
                  if (index(probe%lc, '*palette') == 1 .and. probe%lc /= LC_PALETTE_Z) then
                     ! `fc palette cb V|frac F`: one palette color, the item's (fill and line), as gnuplot's keyentry
                     line%lc = probe%lc
                     line%palette = probe%palette
                  elseif (probe%lc == LC_PALETTE_Z .or. probe%lc == LC_VARIABLE .or. probe%lc == LC_RGB_VARIABLE) then
                     ! `fc palette [z|NAME]`, `fc variable`: the fills (and lines) colored per point, as lc's
                     line%lc = probe%lc
                     if (allocated(probe%colormap)) line%colormap = probe%colormap
                  elseif (index(probe%lc, '*') == 1) then
                     call fail('plot: fc: this color form is not supported (lc variable, lc palette z color the '// &
                               'fills)', iostat, iomsg)
                     return
                  else
                     fill_rgb = probe%lc
                  endif
               endif
            endblock
         elseif (with == 'labels' .and. word == 'hypertext') then
            ! gnuplot's hypertext: the texts shown on mouse-over of their points, not drawn
            hypertext = .true.
         elseif ((with == 'labels' .or. len(keyentry_text) > 0 .or. item_contour_labels) .and. &
                 is_word(word, 'left center centre right norotate point nopoint rotate offset tc textcolor boxed')) then
            ! label options, in any order among the item options (pt, ps, lc are line options)
            if (.not. label_option(i, iomsg, iostat, label_opts, line, rotate_var, self, single_offset, tokens)) return
         elseif (word == 'at' .and. with == 'parallelaxes') then
            allocate(at_x)
            if (.not. next_number(at_x)) return
         elseif (keyword(word, 'whiskerbars', 7_I4P)) then
            ! candlesticks crossbars, a fraction of the box width (1 by default)
            if (allocated(whisker)) deallocate(whisker)
            allocate(whisker)
            whisker = 1.0_R8P
            if (i < size(tokens, kind=I4P)) then
               if (to_number(tokens(i + 1_I4P)%text, whisker)) then
                  i = i + 1_I4P
               else
                  whisker = 1.0_R8P
               endif
            endif
            if (whisker < 0.0_R8P) then
               call fail('plot: whiskerbars takes a fraction of the box width >= 0', iostat, iomsg)
               return
            endif
         elseif (word == 'format') then
            i = i + 1_I4P
            if (i > size(tokens, kind=I4P)) then
               call fail('plot: format needs a quoted string', iostat, iomsg)
               return
            endif
            if (tokens(i)%kind /= TOKEN_STRING) then
               call fail('plot: format needs a quoted string', iostat, iomsg)
               return
            endif
            format = tokens(i)%text
         elseif (keyword(word, 'axes', 2_I4P)) then
            shaping = word
            if (.not. next_word(tokens, i, axes, iostat, iomsg)) return
            if (all(axes /= ['x1y1', 'x1y2', 'x2y1', 'x2y2'])) then
               call fail('plot: axes x1y1, x1y2, x2y1 or x2y2 expected, found "'//axes//'"', iostat, iomsg)
               return
            endif
         elseif (keyword(word, 'title', 1_I4P) .and. at_next) then
            ! `title at ...`: the automatic title, placed
            i = i + 1_I4P
            if (.not. title_place(i, iomsg, iostat, title_at, title_justify, title_xy, tokens)) return
         elseif (keyword(word, 'title', 1_I4P)) then
            i = i + 1_I4P
            if (i > size(tokens, kind=I4P)) then
               call fail('plot: title needs a quoted string or columnhead', iostat, iomsg)
               return
            endif
            ! columnhead_title sets title_column: called on words only (Fortran does not short-circuit .and.)
            is_head = .false.
            if (tokens(i)%kind == TOKEN_WORD) is_head = columnhead_title(tokens(i)%text, head_column)
            ! columnhead(EXPRESSION), its column the value now: `for [i=3:22] '' using i title columnheader(i)`
            if (.not. is_head .and. tokens(i)%kind == TOKEN_WORD) then
               block
                  integer(I4P) :: open !< Opening parenthesis.
                  real(R8P)    :: v    !< Column.

                  open = index(tokens(i)%text, '(', kind=I4P)
                  if (open > 1_I4P .and. tokens(i)%text(len(tokens(i)%text):) == ')') then
                     if (keyword(tokens(i)%text(1:open - 1_I4P), 'columnheader', 3_I4P)) then
                        call range_value(self, tokens(i)%text(open + 1_I4P:len(tokens(i)%text) - 1), v, iostat, iomsg)
                        if (iostat /= 0_I4P) then
                           iomsg = 'plot: title: '//iomsg
                           return
                        endif
                        if (v < 1.0_R8P .or. v /= aint(v)) then
                           call fail('plot: title: columnhead needs a column number, found "'//tokens(i)%text//'"', &
                                     iostat, iomsg)
                           return
                        endif
                        is_head = .true.
                        head_column = int(v, I4P)
                     endif
                  endif
               endblock
            endif
            if (is_head) title_column = head_column
            if (is_head) then
               if (is_function) then
                  call fail('plot: a function has no column header', iostat, iomsg)
                  return
               endif
               ! `columnhead(N)[i:j]`: a substring of the header, as gnuplot's string expressions
               head_piece = 0_I4P
               if (i < size(tokens, kind=I4P)) then
                  if (tokens(i + 1_I4P)%kind == TOKEN_RANGE) then
                     i = i + 1_I4P
                     if (.not. substring_range(tokens(i)%text, head_piece, iomsg, iostat, self)) return
                  endif
               endif
            elseif (tokens(i)%kind == TOKEN_WORD .or. tokens(i)%kind == TOKEN_STRING) then
               ! a string expression: "speed", 'f' . i, sprintf("p = %.2f", p)
               if (.not. string_expression(self, tokens, i, title, iostat, iomsg)) then
                  iomsg = 'plot: title: '//iomsg
                  return
               endif
            else
               call fail('plot: title needs a string or columnhead', iostat, iomsg)
               return
            endif
            has_title = .true.
            ! gnuplot `title ... at beginning|end|X,Y`: by the curve, or a key entry at a screen position
            if (i < size(tokens, kind=I4P)) then
               if (tokens(i + 1_I4P)%kind == TOKEN_WORD .and. tokens(i + 1_I4P)%text == 'at') then
                  i = i + 1_I4P
                  if (.not. title_place(i, iomsg, iostat, title_at, title_justify, title_xy, tokens)) return
               endif
            endif
         elseif (word == 'convexhull' .or. word == 'concavehull' .or. word == 'delaunay') then
            ! gnuplot's hull filters, `expand D` after them (`delaunay`: the triangles, gnuplot's undocumented filter)
            hull = merge(1_I4P, merge(2_I4P, 3_I4P, word == 'concavehull'), word == 'convexhull')
            if (i < size(tokens, kind=I4P)) then
               if (tokens(i + 1_I4P)%text == 'expand') then
                  i = i + 1_I4P
                  if (.not. next_real(tokens, i, hull_expand, iostat, iomsg, self%symbols, host=self)) then
                     iomsg = 'plot: expand: '//iomsg
                     return
                  endif
               endif
            endif
            if (is_function) then
               call fail('plot: '//word//' applies to data, not to the function "'//written//'"', iostat, iomsg)
               return
            endif
         elseif (word == 'zsort') then
            ! gnuplot's zsort filter: the points of each curve drawn in the order of their z (third column)
            zsort_item = .true.
         elseif (word == 'expand' .and. hull > 0_I4P) then
            ! `expand D` of a hull after other options (`concavehull smooth path expand D`)
            if (.not. next_real(tokens, i, hull_expand, iostat, iomsg, self%symbols, host=self)) then
               iomsg = 'plot: expand: '//iomsg
               return
            endif
         elseif (word == 'sharpen') then
            ! gnuplot's sharpen: the extrema of a function found between its samples (data: ignored, as gnuplot)
            sharpen_item = is_function
         elseif (keyword(word, 'notitle', 3_I4P)) then
            title = ''
            has_title = .true.
            ! `notitle columnhead [N]`: no title, the first row still a header
            if (i < size(tokens, kind=I4P)) then
               if (keyword(tokens(i + 1_I4P)%text, 'columnheader', 3_I4P) .or. tokens(i + 1_I4P)%text == 'col') then
                  i = i + 1_I4P
                  head_skipped = .true.
                  if (i < size(tokens, kind=I4P)) then
                     if (verify(tokens(i + 1_I4P)%text, '0123456789') == 0) i = i + 1_I4P
                  endif
               endif
            endif
         elseif (is_word(word, 'noenhanced enhanced')) then
            ! the title as it is, or as enhanced text
            plain_item = word == 'noenhanced'
         elseif (word == 'ls' .or. keyword(word, 'linestyle', 5_I4P)) then
            ! a number or an expression (`ls (i+1)`), as gnuplot
            block
               real(R8P) :: v !< Style number.

               if (.not. next_real(tokens, i, v, iostat, iomsg, self%symbols, host=self)) then
                  iomsg = 'plot: ls: '//iomsg
                  return
               endif
               number = nint(v, I4P)
            endblock
            call apply_line_style(self%line_styles, number, line, self%figure%panels(self%figure%current)%linecolors)
         elseif ((word == 'ps' .or. keyword(word, 'pointsize', 6_I4P)) .and. i < size(tokens, kind=I4P) .and. &
                 is_word(tokens(min(i + 1_I4P, size(tokens, kind=I4P)))%text, 'var variable')) then
            ! gnuplot `ps variable`: each point's size from the column after the style's
            ps_var = .true.
            i = i + 1_I4P
         elseif ((word == 'pt' .or. keyword(word, 'pointtype', 6_I4P)) .and. i < size(tokens, kind=I4P) .and. &
                 is_word(tokens(min(i + 1_I4P, size(tokens, kind=I4P)))%text, 'var variable')) then
            ! gnuplot `pt variable`: each point's type from the column after the sizes' (`ps variable`)
            pt_var = .true.
            i = i + 1_I4P
         elseif (is_line_option(word)) then
            if (.not. (word == 'lc' .or. keyword(word, 'linecolor', 5_I4P) .or. word == 'lt' .or. &
                       keyword(word, 'linetype', 5_I4P))) shaping = word
            ! the linetype number, for boxplot factors in lc variable (`lt 51 lc variable`)
            if ((word == 'lt' .or. keyword(word, 'linetype', 5_I4P)) .and. i < size(tokens, kind=I4P)) then
               if (verify(tokens(i + 1_I4P)%text, '0123456789') == 0 .and. len(tokens(i + 1_I4P)%text) <= 6) &
                  read(tokens(i + 1_I4P)%text, *) item_lt
            endif
            if (.not. line_option(tokens, i, line, iostat, iomsg, self%figure%panels(self%figure%current)%linecolors, &
                                  self%symbols, host=self, dash_patterns=self%figure%dashes)) then
               iomsg = 'plot: '//iomsg
               return
            endif
            if (allocated(line%colormap)) then
               ! `lc palette NAME`: a colormap of `set colormap new NAME`
               if (colormap_index(self, line%colormap) == 0_I4P) then
                  call fail('plot: no colormap "'//line%colormap//'" (set colormap new NAME)', iostat, iomsg)
                  return
               endif
            endif
         elseif (word == 'tc' .or. keyword(word, 'textcolor', 5_I4P)) then
            ! the color of the character points (`pt "c"`), as gnuplot
            block
               character(len=64) :: color !< Color read.

               color = ''
               if (.not. text_color(self, tokens, i, color, iostat, iomsg)) then
                  iomsg = 'plot: '//iomsg
                  return
               endif
               point_tc = trim(color)
            endblock
         elseif (word == 'font') then
            ! the font of the item's labels (`with labels font ",8"`)
            if (.not. font_spec(self, tokens, i, item_font, iostat, iomsg)) then
               iomsg = 'plot: '//iomsg
               return
            endif
         elseif (word == 'volatile') then
            ! gnuplot's volatile (the data may change, for replot and the mouse): read and ignored
            continue
         elseif (keyword(word, 'noautoscale', 6_I4P)) then
            ! gnuplot `noautoscale` (`noauto`): the item out of the autoscaling
            item_noauto = .true.
         elseif (word == '__uncounted') then
            ! foresight's own item (binary_items: the pixel centres of a 3D image): no linetype used up
            item_uncounted = .true.
         elseif (word == 'pixels' .and. (with == 'image' .or. with == 'rgbimage' .or. with == 'rgbalpha')) then
            ! gnuplot draws the image as a rectangle per pixel: foresight's images are drawn so anyway
            continue
         elseif (keyword(word, 'interpolate', 6_I4P) .and. with == 'image') then
            ! foresight's: the image interpolated by the device (gnuplot's svg images, smoothed by the browser)
            item_smooth = .true.
         elseif (arrow_word(word, with)) then
            ! arrow words among the other options of vectors and arrows, as gnuplot (`with vectors lt 4 filled`)
            if (is_word(word, 'head heads nohead backhead filled empty nofilled')) then
               heads = heads//' '//word
            elseif (word == 'noborder') then
               heads = heads//' filled'
            elseif (word == 'size') then
               if (.not. head_size_option(i, iomsg, iostat, item_head, item_head_system, self, tokens)) return
            elseif (word == 'as' .or. keyword(word, 'arrowstyle', 6_I4P)) then
               if (.not. item_arrow_style()) return
            endif
         elseif (splot_mode .and. (keyword(word, 'nocontours', 6_I4P) .or. word == 'nocontour')) then
            ! splot's: no contour lines of the item
            item_nocontours = .true.
         elseif (splot_mode .and. keyword(word, 'nosurface', 6_I4P)) then
            ! splot's: the item's contours only, its surface not drawn
            item_nosurface = .true.
         elseif (splot_mode .and. word == 'nogrid') then
            ! splot's: the item's data as they are, not gridded by set dgrid3d
            item_nogrid = .true.
         elseif (keyword(word, 'palette', 3_I4P)) then
            ! `with lines palette`: gnuplot's short form of `lc palette z`
            line%lc = trim(LC_PALETTE_Z)
         elseif (splot_mode .and. keyword(word, 'nohidden3d', 8_I4P)) then
            ! splot's: the item not hidden by (nor hiding) the surfaces of set hidden3d
            item_nohidden = .true.
         elseif (word == 'mask') then
            ! gnuplot's: the item (pm3d, image) drawn only inside the polygons of the `with mask` item
            item_mask = .true.
         else
            call fail('plot: unsupported option "'//word//'"', iostat, iomsg)
            return
         endif
         ! the data options right after the file are in its automatic title, as gnuplot's (df_open's tokens)
         if (.not. other_seen .and. (keyword(option_word, 'using', 1_I4P) .or. keyword(option_word, 'index', 1_I4P) &
                                     .or. keyword(option_word, 'every', 2_I4P) .or. &
                                     keyword(option_word, 'matrix', 3_I4P) .or. &
                                     keyword(option_word, 'nonuniform', 4_I4P) .or. option_word == 'skip')) then
            title_to = i
         else
            other_seen = .true.
         endif
         i = i + 1_I4P
      enddo
      if (with == 'pm3d' .and. .not. splot_mode) then
         call fail('plot: with pm3d draws the surfaces of splot', iostat, iomsg)
         return
      endif
      if (with == 'readout') then
         if (len(shaping) > 0) then
            call fail('plot: a readout takes lc only among the style options, not "'//shaping//'"', iostat, iomsg)
            return
         endif
         if (allocated(format)) then
            if (len(readout_check(format)) > 0) then
               call fail('plot: '//readout_check(format), iostat, iomsg)
               return
            endif
         endif
      elseif (allocated(format) .and. with /= 'gauge') then
         call fail('plot: format applies to readouts and gauges only', iostat, iomsg)
         return
      endif
      if (with == 'gauge') then
         if (allocated(format)) then
            if (len(readout_check(format)) > 0) then
               call fail('plot: '//readout_check(format), iostat, iomsg)
               return
            endif
         endif
         if (.not. allocated(gauge_scale)) then
            call fail('plot: a gauge needs its scale: with gauge range [A:B]', iostat, iomsg)
            return
         endif
      endif
      if (allocated(line%lc)) then
         ! labels take tc palette z (their colors from the last column), not one palette color
         ! parallel axes take lc palette z (a color per row, gnuplot's using Y:Z)
         if (index(line%lc, '*palette') == 1 .and. (is_word(with, 'readout gauge pie radar rose '// &
                                                                  'spiderplot image rgbimage rgbalpha') .or. &
                                                    (with == 'labels' .and. line%lc /= LC_PALETTE_Z) .or. &
                                                    (with == 'parallelaxes' .and. line%lc /= LC_PALETTE_Z))) then
            call fail('plot: lc palette does not apply to '//with, iostat, iomsg)
            return
         endif
      endif
      if (allocated(at_x) .and. with /= 'parallelaxes') then
         call fail('plot: at applies to parallelaxes only', iostat, iomsg)
         return
      endif
      associate(panel => self%figure%panels(self%figure%current))
         errorbars = with == 'histograms' .and. panel%histogram_mode == 3_I4P
         columns = with == 'histograms' .and. panel%histogram_mode == 2_I4P
      endassociate
      if (keyed .and. with /= 'spiderplot' .and. .not. columns) then
         call fail('plot: key(N) names the rows of a spider plot or of column stacked histograms', iostat, iomsg)
         return
      endif
      if (with == 'histograms' .and. .not. allocated(fs) .and. allocated(group_fs)) fs = group_fs
      if (allocated(whisker) .and. with /= 'candlesticks') then
         call fail('plot: whiskerbars applies to candlesticks only', iostat, iomsg)
         return
      endif
      ! filledcurves without options: those of `set style data|function filledcurves ...`, as gnuplot
      if (with == 'filledcurves' .and. len_trim(curve) == 0 .and. .not. allocated(base)) then
         block
            character(len=:), allocatable :: bad !< Problem (none: checked when set).

            if (is_function) then
               if (allocated(self%function_curve)) call filled_options(self%function_curve, curve, base, bad)
            else
               if (allocated(self%data_curve)) call filled_options(self%data_curve, curve, base, bad)
            endif
         endblock
      endif
      if (allocated(fs) .and. .not. zerr .and. .not. is_word(with, 'boxes filledcurves histograms circles pie gauge '// &
                                            'radar rose boxerrorbars boxxyerror candlesticks boxplot ellipses polygons '// &
                                            'sectors fillsteps surface')) then
         call fail('plot: fs applies to boxes, filledcurves, histograms, circles, the box styles and the panel charts '// &
                   'only', iostat, iomsg)
         return
      endif
      associate(panel => self%figure%panels(self%figure%current))
         if (panel%polar) then
            polar_ok = is_word(with, 'lines points linespoints impulses yerrorbars labels filledcurves sectors readout '// &
                               'polygons surface vectors') &
                       .and. &
                       (.not. allocated(base) .or. polar_base)
            if (allocated(axes)) polar_ok = polar_ok .and. axes == 'x1y1'
            if (.not. polar_ok) then
               call fail('plot: '//POLAR_STYLES, iostat, iomsg)
               return
            endif
            if (panel%xaxis%log .or. panel%yaxis%log) then
               call fail('plot: a polar panel has linear x and y axes (unset logscale)', iostat, iomsg)
               return
            endif
         endif
      endassociate
      grid_rows = 0_I4P
      if (splot_mode .and. is_function .and. .not. keyentry) then
         ! splot f(x,y): its iso-curves as generated rows x y, the function their third field, the expression its title
         if (.not. has_title .and. self%autotitle /= 'none') then
            title = item_glued//item_prefix//written
            auto_title = .true.
            has_title = .true.
         endif
         call function_rows(generated, grid_rows, self, uv_given, uv_inline)
         if (iostat /= 0_I4P) return
         block
            character(len=:), allocatable :: names !< The two dummy variables.

            names = 'x y'
            if (len_trim(self%dummies) > 0) then
               if (word_count(self%dummies) >= 2) then
                  ! the first two names (the list starts with a blank)
                  names = adjustl(self%dummies)
                  names = trim(first_word(names))//' '//trim(first_word(adjustl(names(index(names, ' '):))))
               else
                  names = trim(first_word(self%dummies))//' y'
               endif
            endif
            ! the names of the inline ranges, for this plot
            if (len_trim(range_names(1)) > 0 .or. len_trim(range_names(2)) > 0) then
               block
                  character(len=:), allocatable :: nx !< First name.
                  character(len=:), allocatable :: ny !< Second name.

                  nx = first_word(names)
                  ny = trim(adjustl(names(index(names, ' ') + 1:)))
                  if (len_trim(range_names(1)) > 0) nx = trim(range_names(1))
                  if (len_trim(range_names(2)) > 0) ny = trim(range_names(2))
                  names = nx//' '//ny
               endblock
            endif
            spec = '1:2:('//written//')'
            if (len(para_fields) > 0) then
               ! parametric: the u, v grid, the three functions the fields; named by the inline ranges ([s=0:1] [t=0:2])
               names = 'u v'
               if (len_trim(range_names(1)) > 0) names = trim(range_names(1))//' v'
               if (len_trim(range_names(2)) > 0) names = first_word(names)//' '//trim(range_names(2))
               spec = para_fields
            endif
            using = 'using'
            sampled = names
            call parse_using(spec, fields, iostat, iomsg, self%figure%panels(self%figure%current)%degrees, &
                             self%symbols, sampled=names, host=self)
            if (iostat /= 0_I4P) then
               iomsg = 'splot: '//iomsg
               return
            endif
         endblock
         is_function = .false.
         pseudo = 3_I4P
         file = '++'
      endif
      if (is_function .and. with == 'table') then
         ! gnuplot writes nothing for a function, with a warning
         write(error_unit, '(A)') "foresight: warning: 'with table' requires a data source not a pure function"
         if (size(levels) > 0) then
            if (next_values(iomsg, iostat, levels, self)) then
               i = item_start
               cycle
            endif
            call iteration_end(levels, self)
         endif
         if (i > size(tokens, kind=I4P)) exit
         i = i + 1_I4P
         cycle
      endif
      if (is_function) then
         ! sampled at the end; gnuplot: the expression as written is the title
         if (.not. has_title .and. self%autotitle /= 'none' .and. .not. keyentry) then
            ! the expression as it is, not enhanced text
            title = item_glued//item_prefix//written
            auto_title = .true.
         endif
         palette_lc = ''
         if (allocated(line%lc)) then
            if (line%lc == LC_PALETTE_Z) then
               call fail('plot: lc palette z needs using x:y:z, not the function "'//written//'"', iostat, iomsg)
               return
            elseif (index(line%lc, '*palette') == 1) then
               palette_lc = line%lc
               deallocate(line%lc)
            endif
         endif
         if (with == 'boxes' .or. with == 'filledcurves') then
            ! gnuplot fills functions too: the boxes or the curve of the samples (a y=V base filled after sampling)
            if (allocated(fs)) then
               if (.not. fill_ok(fs)) return
            endif
            if (len(curve) > 0) then
               call above_below_base(curve, base, .false.)
               if ((index(curve, 'x') > 0 .or. index(curve, ' y') > 0) .and. allocated(base)) then
                  call fail('plot: filledcurves x1, x2, y1, y2, x=V, xy= fill to the plot, a line or a point: not '// &
                            'with y=V', iostat, iomsg)
                  return
               endif
               if ((index(curve, 'above') > 0 .or. index(curve, 'below') > 0) .and. .not. allocated(base)) then
                  call fail('plot: filledcurves above and below need y=V for a function', iostat, iomsg)
                  return
               endif
               call self%figure%plot([real(R8P) ::], [real(R8P) ::], title=title, with=with, lc=line%lc, &
                                     lw=line%lw, dt=line%dt, axes=axes, base=base, fs=fs, curve=curve)
            else
               call self%figure%plot([real(R8P) ::], [real(R8P) ::], title=title, with=with, lc=line%lc, &
                                     lw=line%lw, dt=line%dt, axes=axes, base=base, fs=fs)
            endif
         else
            call self%figure%plot([real(R8P) ::], [real(R8P) ::], title=title, with=with, lc=line%lc, lw=line%lw, &
                                  dt=line%dt, ps=line%ps, axes=axes, pt=line%pt)
         endif
         if (len(palette_lc) > 0) call paint_last(line, palette_lc, self, zcolors)
         call mark_last
         call fill_last(cfill, fill_rgb, self, with)
         call push(functions, func)
         sharpens = [sharpens, sharpen_item]
         if (self%parametric) call push(yfunctions, yfunc)
         if (allocated(base)) then
            own_base = [own_base, base]
         else
            own_base = [own_base, ieee_value(1.0_R8P, ieee_quiet_nan)]
         endif
         ! a plain reshape: through block temporaries and move_alloc, nvfortran 26.9 -O2 miscompiled plot_command
         ! (checks 85, 96, 124, 134, 147 and the keys golden failed)
         own_range = reshape([own_range, item_range], [2, size(functions)])
         own_set = reshape([own_set, item_set], [2, size(functions)])
         ! associate alias: see the gfortran 16 -fcheck=bounds workaround in foresight_figure
         associate(panel => self%figure%panels(self%figure%current))
            slots = [slots, size(panel%series, kind=I4P)]
         endassociate
         if (size(levels) > 0) then
            if (next_values(iomsg, iostat, levels, self)) then
               i = item_start
               cycle
            endif
            call iteration_end(levels, self)
         endif
         if (i > size(tokens, kind=I4P)) exit
         i = i + 1_I4P
         cycle
      endif
      ! data
      z_read = .false.
      dz_read = .false.
      one_column3d = .false.
      shown_spec = spec
      if (splot_mode) then
         call splot_columns
         if (iostat /= 0_I4P) return
      elseif (is_matrix .and. (allocated(fields) .or. .not. is_word(with, 'image rgbimage rgbalpha'))) then
         ! a matrix with using fields or another style than image: its rows x y z read as data, as gnuplot's
         call matrix_rows
         if (iostat /= 0_I4P) return
      endif
      if (is_matrix .and. with /= 'image') then
         if (with == 'rgbimage' .or. with == 'rgbalpha') then
            call fail('plot: '//with//' takes using x:y:r:g:b'//trim(merge(':a', '  ', with == 'rgbalpha'))// &
                      ', not a matrix', iostat, iomsg)
            return
         endif
         call fail('plot: matrix data are plotted with image', iostat, iomsg)
         return
      endif
      ! the text of labels (third using field, a plain column; 3 by default), read as the xtic labels are
      if (with == 'labels') then
         if (label_col > 0_I4P) then
            ! tic labels too (`using 0:1:(text):xticlabels(2)`, gnuplot's timedat): kept apart from the text
            tic_col = label_col
            tic_field = label_field
            label_col = 0_I4P
         endif
         if (.not. allocated(fields)) then
            label_col = 3_I4P
            call label_field%set_column(label_col)
         elseif (size(fields) >= 3_I4P + merge(1_I4P, 0_I4P, rotate_var) + merge(1_I4P, 0_I4P, ps_var) + &
                                   merge(1_I4P, 0_I4P, pt_var) + merge(1_I4P, 0_I4P, variable_lc() .or. palette_z_lc())) &
            then
            ! a column number (its text) or an expression: a string (`(sprintf(...))`, `(strcol(1))`), or a number
            ! written as the text of the first column it reads, as gnuplot; the rotation (`rotate variable`) and the
            ! color (tc variable) columns after it
            word = third_field(spec)
            if (word == '0' .or. word == '-1' .or. word == '-2') then
               ! a pseudo-column: its integer as the text, gnuplot's "label hack"
               label_col = 1_I4P
               call label_field%compile('sprintf("%d", int(column('//word//')))', iostat, iomsg)
               if (iostat /= 0_I4P) return
            elseif (len(word) > 0 .and. verify(word, '0123456789') == 0 .and. len(word) <= 9) then
               read(word, *) label_col
               call label_field%set_column(label_col)
            else
               label_col = 1_I4P
               label_field = fields(3)
            endif
            ! further columns read and ignored, as gnuplot (circles.dem's x:y:text:0)
            kept = [fields(1:2), fields(4:3_I4P + merge(1_I4P, 0_I4P, rotate_var) + merge(1_I4P, 0_I4P, ps_var) + &
                                             merge(1_I4P, 0_I4P, pt_var) + &
                                             merge(1_I4P, 0_I4P, variable_lc() .or. palette_z_lc()))]
            call move_alloc(kept, fields)
         else
            call fail('plot: labels needs using x:y:text_column', iostat, iomsg)
            return
         endif
      endif
      ! a boxplot factor (fourth using field): the text of a plain column, read as the xtic labels are
      if (with == 'boxplot' .and. allocated(fields)) then
         if (size(fields) == 4) then
            if (label_col > 0_I4P) then
               call fail('plot: a boxplot takes a factor column or xtic(), not both', iostat, iomsg)
               return
            endif
            word = trim(adjustl(spec(index(spec, ':', back=.true.) + 1:)))
            if (len(word) == 0 .or. verify(word, '0123456789') /= 0 .or. len(word) > 9) then
               call fail('plot: the boxplot factor (4th using field) must be a column number', iostat, iomsg)
               return
            endif
            read(word, *) label_col
            call label_field%set_column(label_col)
            kept = fields(1:3)
            call move_alloc(kept, fields)
         endif
      endif
      ! reloaded to keep the cell texts, for the labels and strcol
      time_axis(1) = merge(self%time_data(4), self%time_data(1), axes(2:2) == '2')
      time_axis(2) = merge(self%time_data(3), self%time_data(2), axes(4:4) == '2')
      needs_text = label_col > 0_I4P .or. any(time_axis) .or. with == 'table'
      if (allocated(fields)) needs_text = needs_text .or. any(fields%uses_text())
      if (pseudo > 0_I4P) then
         ! generated for each item: its rows follow the ranges and samples now
         block
            character(len=:), allocatable :: rows !< Generated rows.

            call pseudo_rows(rows, generated, pseudo, sample_range, sample_set, sample_step, self)
            if (iostat /= 0_I4P) return
            call load_data(self, data, file, iostat, iomsg, keep_text=needs_text, content=rows)
            if (iostat /= 0_I4P) return
         endblock
         loaded = ''
      elseif (file /= loaded .or. (needs_text .and. .not. data%has_text) .or. skip /= loaded_skip) then
         call load_data(self, data, file, iostat, iomsg, keep_text=needs_text, skip=skip)
         if (iostat /= 0_I4P) return
         loaded = file
         loaded_skip = skip
         call register_file(self, file)
      endif
      if (with == 'table') then
         call table_item
         if (iostat /= 0_I4P) return
         if (size(levels) > 0) then
            if (next_values(iomsg, iostat, levels, self)) then
               i = item_start
               cycle
            endif
            call iteration_end(levels, self)
         endif
         if (i > size(tokens, kind=I4P)) exit
         i = i + 1_I4P
         cycle
      endif
      if (with == 'image' .or. with == 'rgbimage' .or. with == 'rgbalpha') then
         call image_item
         if (iostat /= 0_I4P) return
         associate(panel => self%figure%panels(self%figure%current))
            if (size(panel%series) > 0) panel%series(size(panel%series))%masked = item_mask
         endassociate
         if (i > size(tokens, kind=I4P)) exit
         i = i + 1_I4P
         cycle
      endif
      ! columns: gnuplot defaults are 1:2 (0:1 for one column), 1:2:3 for x/y error bars, 1:2:3:4 for xy error bars;
      ! the styles reading more columns read as many as the data's first row has, up to a count the style takes
      ! (gnuplot's df_readline: the columns present, then the style's case by their number), but with a color column
      one_field = .false.
      weight_one = .false.
      if (binned .and. len(filter) > 0) then
         call fail('plot: bins and smooth '//filter//': not both', iostat, iomsg)
         return
      endif
      if (.not. allocated(fields)) then
         ncols = 0_I4P
         if (.not. (variable_lc() .or. palette_z_lc())) ncols = data%leading_cells()
         select case (with)
         case ('yerrorbars', 'xerrorbars', 'yerrorlines', 'xerrorlines')
            ! x:y:delta, or x:y:low:high
            fields = plain_columns(first_columns(merge(4_I4P, 3_I4P, ncols >= 4_I4P)))
         case ('xyerrorbars', 'xyerrorlines', 'boxxyerror')
            ! x:y:xdelta:ydelta, or x:y:xlow:xhigh:ylow:yhigh
            fields = plain_columns(first_columns(merge(6_I4P, 4_I4P, ncols >= 6_I4P)))
         case ('boxerrorbars')
            fields = plain_columns([1_I4P, 2_I4P, 3_I4P])
         case ('candlesticks')
            ! x:open:low:high:close, then the width
            fields = plain_columns(first_columns(merge(6_I4P, 5_I4P, ncols >= 6_I4P)))
         case ('financebars')
            fields = plain_columns([1_I4P, 2_I4P, 3_I4P, 4_I4P, 5_I4P])
         case ('vectors', 'arrows', 'sectors')
            fields = plain_columns([1_I4P, 2_I4P, 3_I4P, 4_I4P])
         case ('histograms', 'pie', 'radar', 'rose', 'gauge', 'parallelaxes', 'spiderplot')
            ! one value per row: the first column at the point numbers
            fields = plain_columns([0_I4P, 1_I4P])
         case default
            if (with == 'circles' .and. ncols >= 3_I4P) then
               ! x:y:radius, or x:y:radius:start:end (a fourth column alone is not read)
               fields = plain_columns(first_columns(merge(5_I4P, 3_I4P, ncols >= 5_I4P)))
            elseif (with == 'ellipses' .and. ncols >= 3_I4P) then
               ! x:y:diameter, x:y:major:minor, x:y:major:minor:angle
               fields = plain_columns(first_columns(min(ncols, 5_I4P)))
            elseif (with == 'boxes' .and. ncols >= 3_I4P) then
               ! x:y:width
               fields = plain_columns(first_columns(3_I4P))
            elseif (with == 'filledcurves' .and. ncols >= 3_I4P .and. len(curve) == 0 .and. .not. allocated(base) &
                    .and. hull == 0_I4P .and. len(filter) == 0 .and. .not. binned) then
               ! x:y1:y2, a band (gnuplot's x1 keeps x:y; its y1=V takes the band, which foresight refuses: both 1:2;
               ! a hull or a smoothing of the points x:y, convex_hull.dem)
               fields = plain_columns(first_columns(3_I4P))
            else
               call data%default_using(ux, uy)
               fields = plain_columns([ux, uy])
               ! a single column binned or smoothed by frequency or kdensity: x, each point of weight 1, as gnuplot
               weight_one = ux == 0_I4P .and. (binned .or. filter == 'frequency' .or. filter == 'kdensity')
            endif
         endselect
         one_field = is_word(with, 'histograms pie radar rose gauge parallelaxes spiderplot')
      elseif (size(fields) == 1) then
         one_field = .true.
         weight_one = binned .or. filter == 'frequency' .or. filter == 'kdensity'
         call point%set_column(0_I4P)
         kept = [point, fields(1)]
         call move_alloc(kept, fields)
      elseif ((with == 'histograms' .and. size(fields) == 2 .and. variable_lc()) .or. &
              (with == 'parallelaxes' .and. size(fields) == 2 .and. (variable_lc() .or. palette_z_lc()))) then
         ! histograms Y:COLOR with lc variable, at the point numbers
         call point%set_column(0_I4P)
         kept = [point, fields]
         call move_alloc(kept, fields)
      elseif (errorbars .and. (size(fields) == 2 .or. size(fields) == 3)) then
         ! errorbars histograms: Y:ERR or Y:LOW:HIGH, at the point numbers
         one_field = .true.
         call point%set_column(0_I4P)
         kept = [point, fields]
         call move_alloc(kept, fields)
      endif
      ! time data (gnuplot `set xdata time`): the x field and the y field read with the timefmt
      if (.not. one_field) then
         if (time_axis(1)) call fields(1)%set_time(self%timefmt)
         if (time_axis(2) .and. size(fields) >= 2) call fields(2)%set_time(self%timefmt)
      endif
      ! lc variable: the last field is the color column, out of the style's fields
      lcvar = .false.
      lcz = .false.
      if (allocated(line%lc)) then
         lcvar = line%lc == LC_VARIABLE .or. line%lc == LC_RGB_VARIABLE
         lcz = line%lc == LC_PALETTE_Z
      endif
      ! boxplot factors in lc variable: each box in the linetype of its factor index from the item's (gnuplot 6.0), no
      ! color column
      box_lcvar = .false.
      if (lcvar .and. with == 'boxplot' .and. label_col > 0_I4P) box_lcvar = line%lc == LC_VARIABLE
      if (box_lcvar) then
         lcvar = .false.
         deallocate(line%lc)
      endif
      if (lcvar .or. lcz) then
         word = trim(merge('lc palette z', 'lc variable ', lcz))
         if (.not. is_word(with, 'lines points linespoints impulses vectors arrows circles ellipses boxes '// &
                           'candlesticks financebars boxxyerror boxerrorbars histograms filledcurves polygons '// &
                           'xerrorbars yerrorbars xyerrorbars xerrorlines yerrorlines xyerrorlines labels '// &
                           'parallelaxes pm3d sectors')) then
            call fail('plot: '//word//' applies to lines, points, linespoints, impulses, vectors, arrows, circles, '// &
                      'ellipses, boxes, boxerrorbars, boxxyerror, candlesticks, financebars, histograms, filledcurves, '// &
                      'polygons, sectors, the error bars, parallel axes and labels (tc variable), not to '//with, iostat, &
                      iomsg)
            return
         endif
         if (one_field .or. size(fields) < 3) then
            call fail('plot: '//word//' needs using x:y:'//trim(merge('z    ', 'color', lcz)), iostat, iomsg)
            return
         endif
         if (len(filter) > 0 .or. binned) then
            call fail('plot: '//word//' does not go with smooth nor bins', iostat, iomsg)
            return
         endif
      endif
      nbar = size(fields, kind=I4P) - 2_I4P - merge(1_I4P, 0_I4P, lcvar .or. lcz) - merge(1_I4P, 0_I4P, ps_var) - &
             merge(1_I4P, 0_I4P, pt_var)
      if (binned .and. nbar /= 0_I4P) then
         call fail('plot: bins need using X or X:Y', iostat, iomsg)
         return
      endif
      select case (with)
      case ('yerrorbars', 'xerrorbars', 'yerrorlines', 'xerrorlines')
         if (nbar /= 1_I4P .and. nbar /= 2_I4P) then
            call fail('plot: '//with//' needs using x:y:delta or x:y:low:high', iostat, iomsg)
            return
         endif
      case ('xyerrorbars', 'xyerrorlines')
         if (nbar /= 2_I4P .and. nbar /= 4_I4P) then
            call fail('plot: '//with//' needs using x:y:dx:dy or x:y:xlow:xhigh:ylow:yhigh', iostat, iomsg)
            return
         endif
      case ('histograms', 'pie', 'radar', 'rose', 'parallelaxes', 'spiderplot')
         if (.not. (one_field .or. (with == 'histograms' .and. lcvar .and. nbar == 0_I4P) .or. &
                    (with == 'parallelaxes' .and. (lcvar .or. lcz) .and. nbar == 0_I4P))) then
            call fail('plot: '//with//' needs using Y or Y:xtic(N) (the rows are the point numbers)', iostat, iomsg)
            return
         endif
      case ('boxerrorbars')
         if (nbar < 1_I4P .or. nbar > 3_I4P) then
            call fail('plot: boxerrorbars needs using x:y:ydelta[:width] or x:y:ylow:yhigh:width', iostat, iomsg)
            return
         endif
      case ('boxxyerror')
         if (nbar /= 2_I4P .and. nbar /= 4_I4P) then
            call fail('plot: boxxyerror needs using x:y:xdelta:ydelta or x:y:xlow:xhigh:ylow:yhigh', iostat, iomsg)
            return
         endif
      case ('candlesticks', 'financebars')
         if (nbar /= 3_I4P .and. .not. (nbar == 4_I4P .and. with == 'candlesticks')) then
            call fail('plot: '//with//' needs using x:open:low:high:close'// &
                      trim(merge('[:width]', '        ', with == 'candlesticks')), iostat, iomsg)
            return
         endif
      case ('vectors', 'arrows')
         if (arrow_var .and. (lcvar .or. lcz)) then
            call fail('plot: arrowstyle variable takes the colors of the arrow styles (no lc variable nor palette)', &
                      iostat, iomsg)
            return
         endif
         if (arrow_var .and. nbar /= 3_I4P .and. nbar /= 4_I4P) then
            call fail('plot: '//with//' arrowstyle variable needs using x:y:'// &
                      trim(merge('xdelta:ydelta', 'length:angle ', with == 'vectors'))//':style[:z]', iostat, iomsg)
            return
         elseif (.not. arrow_var .and. nbar /= 2_I4P) then
            call fail('plot: '//with//' needs using x:y:'//trim(merge('xdelta:ydelta', 'length:angle ', with == 'vectors')), &
                      iostat, iomsg)
            return
         endif
      case ('ellipses')
         if (nbar > 3_I4P) then
            call fail('plot: ellipses needs using x:y[:diameter|:major:minor[:angle]]', iostat, iomsg)
            return
         endif
      case ('sectors')
         if (nbar /= 2_I4P .and. nbar /= 4_I4P) then
            call fail('plot: sectors needs using azimuth:radius:angle:width[:x0:y0]', iostat, iomsg)
            return
         endif
      case ('surface')
         ! gnuplot's polar gridded surface: theta:r:z, polar only
         if (.not. self%figure%panels(self%figure%current)%polar) then
            call fail('plot: with surface needs set polar (gnuplot: for non-polar gridded surfaces use splot)', &
                      iostat, iomsg)
            return
         endif
         if (nbar /= 1_I4P) then
            call fail('plot: surface needs using theta:r:z', iostat, iomsg)
            return
         endif
      case ('polygons', 'labels')
         if (nbar /= merge(1_I4P, 0_I4P, rotate_var .and. with == 'labels')) then
            call fail('plot: '//with//' needs using x:y'//trim(merge(':text_column', '            ', with == 'labels')), &
                      iostat, iomsg)
            return
         endif
      case ('boxplot')
         if (nbar > 1_I4P .or. one_field) then
            call fail('plot: boxplot needs using x:y[:width[:factor column]]', iostat, iomsg)
            return
         endif
      case ('circles')
         if (nbar /= 0_I4P .and. nbar /= 1_I4P .and. nbar /= 3_I4P) then
            call fail('plot: circles needs using x:y, x:y:radius or x:y:radius:start:end', iostat, iomsg)
            return
         endif
      case ('boxes')
         if (nbar > 1_I4P) then
            call fail('plot: boxes needs using x:y or x:y:width', iostat, iomsg)
            return
         endif
      case ('filledcurves')
         if (nbar > 1_I4P) then
            call fail('plot: filledcurves needs using x:y or x:y1:y2', iostat, iomsg)
            return
         endif
         if (nbar == 1_I4P .and. self%figure%panels(self%figure%current)%polar) then
            call fail('plot: '//POLAR_STYLES, iostat, iomsg)
            return
         endif
         if (nbar == 1_I4P .and. allocated(base)) then
            call fail('plot: filledcurves y=V fills to a line, a band x:y1:y2 between two curves: not both', &
                      iostat, iomsg)
            return
         endif
      case default
         ! smooth acsplines: X:Y:WEIGHT, the weights read by the smoothing; polar theta:r:z data (gnuplot's polar grid
         ! demos) drawn as points or lines, the z ignored as gnuplot
         if (nbar /= 0_I4P .and. .not. (nbar == 1_I4P .and. filter == 'acsplines') .and. .not. (nbar == 1_I4P .and. &
             self%figure%panels(self%figure%current)%polar .and. is_word(with, 'points lines linespoints')) .and. &
             .not. (nbar == 1_I4P .and. zsort_item) .and. .not. ((nbar == 1_I4P .or. nbar == 2_I4P) .and. zerr)) then
            call fail('plot: '//with//' needs using X:Y or Y', iostat, iomsg)
            return
         endif
      endselect
      ! a band x:y1:y2 of filledcurves takes the curve filters (each curve smoothed on the same samples), as gnuplot
      band_smooth = with == 'filledcurves' .and. nbar == 1_I4P .and. is_word(filter, CURVE_MODES) .and. &
                    filter /= 'acsplines'
      if (len(filter) > 0 .and. nbar /= 0_I4P .and. .not. (nbar == 1_I4P .and. filter == 'acsplines') .and. &
          .not. band_smooth) then
         call fail('plot: smooth applies to lines, points and linespoints, not to '//with, iostat, iomsg)
         return
      endif
      if (.not. has_title) then
         select case (self%autotitle)
         case ('columnhead')
            title_column = 0_I4P
         case ('file')
            ! gnuplot: the item as written, '' included, as it is (not enhanced text)
            call item_auto_title(text, tokens(item_first)%first, tokens(item_first)%last, tokens(title_to)%last, &
                                 written, quote, shown_spec, using, title)
            title = item_glued//title
            auto_title = .true.
         endselect
      endif
      ! the first row of each dataset is a header as soon as one is used, as gnuplot
      headed = title_column >= 0_I4P .or. self%autotitle == 'columnhead' .or. any(fields%name_count() > 0_I4P) .or. &
               self%column_headers .or. head_skipped .or. data%header_row
      if (headed) then
         missing = data%missing_name(fields, set_index)
         if (len(missing) > 0) then
            call fail('plot: no column with header "'//missing//'" in "'//file//'"', iostat, iomsg)
            return
         endif
         if (title_column >= 0_I4P) then
            title = header_title(max(0_I4P, set_index), data, fields, title_column)
            if (head_piece(1) > 0_I4P) &
               title = title(min(head_piece(1), len(title, kind=I4P) + 1_I4P):min(head_piece(2), len(title, kind=I4P)))
         endif
      endif
      if (label_col > 0_I4P) then
         if (label_col2 > 0_I4P) &
            call data%table(fields, set_index, every, values, header=headed, labels=labels2, label=label_field2, host=self)
         if (tic_col > 0_I4P) &
            call data%table(fields, set_index, every, values, header=headed, labels=ticlabels, label=tic_field, host=self)
         if (z_read .and. (smooth3d_on() .or. dz_read)) then
            call data%table([fields, wfield, zfield], set_index, every, values, header=headed, labels=xlabels, &
                            label=label_field, sets=row_sets, host=self)
         elseif (z_read) then
            call data%table([fields, zfield], set_index, every, values, header=headed, labels=xlabels, &
                            label=label_field, sets=row_sets, host=self)
         else
            call data%table(fields, set_index, every, values, header=headed, labels=xlabels, label=label_field, host=self)
         endif
      else
         if (z_read .and. (smooth3d_on() .or. dz_read)) then
            call data%table([fields, wfield, zfield], set_index, every, values, header=headed, sets=row_sets, host=self)
         elseif (z_read) then
            call data%table([fields, zfield], set_index, every, values, header=headed, sets=row_sets, host=self)
         else
            call data%table(fields, set_index, every, values, header=headed, host=self)
         endif
         if (allocated(xlabels)) deallocate(xlabels)
      endif
      if (z_read) then
         ! the heights apart, the other columns the plot's
         ! a plain reassignment: nvfortran 26.9 broke the values of every plot (2D too) after a move_alloc into them
         ! in a block here
         z3 = values(:, size(values, 2))
         values = values(:, 1:size(values, 2) - 1)
         ! zerrorfill: x:y:z:dz (z - dz to z + dz) or x:y:z:zlow:zhigh, gnuplot's
         if (zerr) then
            if (size(values, 2) == 3) then
               zerr_lo = z3 - values(:, 3)
               zerr_hi = z3 + values(:, 3)
            elseif (size(values, 2) == 4) then
               zerr_lo = values(:, 3)
               zerr_hi = values(:, 4)
            else
               call fail('splot: zerrorfill wants 4 or 5 input columns', iostat, iomsg)
               return
            endif
            values = values(:, 1:2)
         endif
         if (smooth3d_on() .or. dz_read) then
            w3 = values(:, size(values, 2))
            values = values(:, 1:size(values, 2) - 1)
         endif
         if (one_column3d) call scan_numbers(values, row_sets)
      endif
      if (weight_one) then
         values(:, 1) = values(:, 2)
         values(:, 2) = 1.0_R8P
      endif
      ! pt variable: the types column (the last, or before the color one) out of the values: gnuplot's int(v), a dot
      ! for 0 and less
      if (pt_var .and. size(values, 2) >= 3) then
         block
            integer(I4P)              :: c    !< Types column.
            integer(I4P), allocatable :: rest(:) !< The other columns.
            integer(I4P)              :: k    !< Column counter.

            c = size(values, 2, kind=I4P) - merge(1_I4P, 0_I4P, lcvar .or. lcz)
            allocate(point_types(size(values, 1)))
            do k = 1_I4P, size(values, 1, kind=I4P)
               point_types(k) = 0_I4P
               if (ieee_is_finite(values(k, c))) then
                  if (abs(values(k, c)) < 1.0e9_R8P) point_types(k) = max(0_I4P, int(values(k, c), I4P))
               endif
            enddo
            rest = pack([(k, k = 1_I4P, size(values, 2, kind=I4P))], [(k /= c, k = 1_I4P, size(values, 2, kind=I4P))])
            values = values(:, rest)
         endblock
      endif
      ! ps variable: the sizes column (the last, or before the color one) out of the values
      if (ps_var .and. size(values, 2) >= 3) then
         block
            integer(I4P)              :: c    !< Sizes column.
            integer(I4P), allocatable :: rest(:) !< The other columns.
            integer(I4P)              :: k    !< Column counter.

            c = size(values, 2, kind=I4P) - merge(1_I4P, 0_I4P, lcvar .or. lcz)
            point_sizes = values(:, c)
            rest = pack([(k, k = 1_I4P, size(values, 2, kind=I4P))], [(k /= c, k = 1_I4P, size(values, 2, kind=I4P))])
            values = values(:, rest)
         endblock
      endif
      if (hull > 0_I4P) then
         call hull_filter(hull, hull_expand, self, values, filtered, xlabels)
         deallocate(values)
         allocate(values(size(filtered, 1), size(filtered, 2)))
         values = filtered
         deallocate(filtered)
      endif
      if (zsort_item) then
         call zsort_filter(values, filtered, xlabels)
         deallocate(values)
         allocate(values(size(filtered, 1), size(filtered, 2)))
         values = filtered
         deallocate(filtered)
      endif
      if (with == 'surface') then
         call surface_grid(fs, lcz, line, self, surface_item, values, filtered, with, xlabels)
         deallocate(values)
         allocate(values(size(filtered, 1), size(filtered, 2)))
         values = filtered
         deallocate(filtered)
      endif
      x = values(:, 1)
      y = values(:, 2)
      ! gnuplot `set link x2|y2`: values on the linked axis plotted on the first one (through `inverse`)
      associate(panel => self%figure%panels(self%figure%current))
         if (axes(1:2) == 'x2' .and. panel%link_x2) then
            if (panel%link_x2_via) then
               block
                  integer(I4P) :: r !< Row.

                  do r = 1_I4P, size(x, kind=I4P)
                     x(r) = panel%link_maps(2)%value_at(x(r), host=self)
                  enddo
               endblock
            endif
            axes(1:2) = 'x1'
         endif
         if (axes(3:4) == 'y2' .and. panel%link_y2) then
            if (panel%link_y2_via) then
               block
                  integer(I4P) :: r !< Row.

                  do r = 1_I4P, size(y, kind=I4P)
                     y(r) = panel%link_maps(4)%value_at(y(r), host=self)
                  enddo
               endblock
            endif
            axes(3:4) = 'y1'
         endif
      endassociate
      if (lcvar) call variable_colors(values(:, size(values, 2)), line%lc == LC_RGB_VARIABLE, point_colors, self)
      ! pm3d `lc rgb variable`: the packed colors themselves, each quadrangle colored from its corners' (gnuplot's)
      rgb_lines = .false.
      if (lcvar) then
         if (allocated(line%lc)) rgb_lines = with /= 'pm3d' .and. line%lc == LC_RGB_VARIABLE
         if (with == 'pm3d' .or. rgb_lines) rgb_packed = values(:, size(values, 2))
      endif
      if (arrow_var) then
         ! the style column, and the palette value of the styles with lc palette z
         arrow_tags = values(:, 5)
         if (size(values, 2) >= 6) then
            arrow_z = values(:, 6)
         else
            if (allocated(arrow_z)) deallocate(arrow_z)
            allocate(arrow_z(size(values, 1)))
            arrow_z = ieee_value(1.0_R8P, ieee_quiet_nan)
         endif
      endif
      if (with == 'labels' .and. rotate_var) label_rotations = values(:, 3)
      if (lcz) then
         ! a row with an undefined field is no point for gnuplot: nor a palette value of the color axis
         zcolors = values(:, size(values, 2))
         block
            integer(I4P) :: r !< Row.

            do r = 1_I4P, size(values, 1, kind=I4P)
               if (.not. all(ieee_is_finite(values(r, :)))) zcolors(r) = ieee_value(1.0_R8P, ieee_quiet_nan)
            enddo
         endblock
      endif
      ! lc palette: the series gets its palette colors once added (paint_last); no SVG color meanwhile
      palette_lc = ''
      if (allocated(line%lc)) then
         if (index(line%lc, '*palette') == 1) then
            palette_lc = line%lc
            deallocate(line%lc)
         endif
      endif
      if (binned) then
         ! associate alias: see the gfortran 16 -fcheck=bounds workaround in foresight_figure
         associate(panel => self%figure%panels(self%figure%current))
            call bin_values(values(:, 1), values(:, 2), nbins, binrange(1), binrange(2), binwidth, binavg, &
                            merge(panel%x2axis%log, panel%xaxis%log, axes(1:2) == 'x2'), &
                            merge(panel%y2axis%log, panel%yaxis%log, axes(3:4) == 'y2'), x, y, bin_edges, word)
         endassociate
         if (len(word) > 0) then
            call fail('plot: bins: '//word, iostat, iomsg)
            return
         endif
      elseif (is_word(filter, CURVE_MODES)) then
         call curve_filter(x, y, axes, band_low, band_smooth, bandwidth, filter, iomsg, iostat, self, values)
         if (iostat /= 0_I4P) return
      elseif (filter == 'path') then
         call path_filter(axes, self, values, with, x, y)
      elseif (len(filter) > 0) then
         ! associate alias: see the gfortran 16 -fcheck=bounds workaround in foresight_figure
         associate(panel => self%figure%panels(self%figure%current))
            call smooth(filter, values(:, 1), values(:, 2), merge(panel%x2axis%log, panel%xaxis%log, axes(1:2) == 'x2'), &
                        merge(panel%y2axis%log, panel%yaxis%log, axes(3:4) == 'y2'), x, y)
         endassociate
      endif
      if (allocated(xlow)) deallocate(xlow, xhigh)
      if (allocated(ylow)) deallocate(ylow)
      if (allocated(yhigh)) deallocate(yhigh)
      if (allocated(widths)) deallocate(widths)
      select case (with)
      case ('boxes')
         if (nbar == 1_I4P) widths = values(:, 3)
      case ('circles')
         if (nbar >= 1_I4P) widths = values(:, 3)
         if (allocated(arcs)) deallocate(arcs)
         if (nbar == 3_I4P) arcs = transpose(values(:, 4:5))
      case ('filledcurves')
         if (nbar == 1_I4P) ylow = values(:, 3)
         if (band_smooth .and. allocated(band_low)) ylow = band_low
      case ('histograms')
         if (errorbars .and. nbar == 1_I4P) then
            ylow = y - values(:, 3)
            yhigh = y + values(:, 3)
         elseif (errorbars .and. nbar == 2_I4P) then
            ylow = values(:, 3)
            yhigh = values(:, 4)
         elseif (errorbars) then
            call fail('plot: errorbars histograms need using Y:ERR or Y:LOW:HIGH', iostat, iomsg)
            return
         endif
      case ('boxerrorbars')
         if (nbar == 3_I4P) then
            ylow = values(:, 3)
            yhigh = values(:, 4)
            widths = values(:, 5)
         else
            ylow = y - values(:, 3)
            yhigh = y + values(:, 3)
            if (nbar == 2_I4P) widths = values(:, 4)
         endif
         ! a width <= 0 means the boxwidth, as gnuplot
         if (allocated(widths)) where (.not. widths > 0.0_R8P) widths = ieee_value(1.0_R8P, ieee_quiet_nan)
      case ('boxxyerror')
         if (nbar == 2_I4P) then
            xlow = x - values(:, 3)
            xhigh = x + values(:, 3)
            ylow = y - values(:, 4)
            yhigh = y + values(:, 4)
         else
            xlow = values(:, 3)
            xhigh = values(:, 4)
            ylow = values(:, 5)
            yhigh = values(:, 6)
         endif
      case ('candlesticks', 'financebars')
         ylow = values(:, 3)
         yhigh = values(:, 4)
         closes = values(:, 5)
         if (nbar == 4_I4P) widths = values(:, 6)
      case ('boxplot')
         if (nbar >= 1_I4P) widths = values(:, 3)
      case ('vectors', 'arrows')
         xlow = values(:, 3)
         xhigh = values(:, 4)
      case ('ellipses')
         if (nbar >= 1_I4P) xlow = values(:, 3)
         if (nbar == 1_I4P) xhigh = values(:, 3)
         if (nbar >= 2_I4P) xhigh = values(:, 4)
         if (nbar == 3_I4P) ylow = values(:, 5)
      case ('sectors')
         xlow = values(:, 3)
         xhigh = values(:, 4)
         if (nbar == 4_I4P) then
            if (allocated(arcs)) deallocate(arcs)
            arcs = transpose(values(:, 5:6))
         endif
      case ('yerrorbars', 'yerrorlines')
         if (nbar == 1_I4P) then
            ylow = y - values(:, 3)
            yhigh = y + values(:, 3)
         else
            ylow = values(:, 3)
            yhigh = values(:, 4)
         endif
      case ('xerrorbars', 'xerrorlines')
         if (nbar == 1_I4P) then
            xlow = x - values(:, 3)
            xhigh = x + values(:, 3)
         else
            xlow = values(:, 3)
            xhigh = values(:, 4)
         endif
      case ('xyerrorbars', 'xyerrorlines')
         if (nbar == 2_I4P) then
            xlow = x - values(:, 3)
            xhigh = x + values(:, 3)
            ylow = y - values(:, 4)
            yhigh = y + values(:, 4)
         else
            xlow = values(:, 3)
            xhigh = values(:, 4)
            ylow = values(:, 5)
            yhigh = values(:, 6)
         endif
      endselect
      ! unallocated optional arguments are absent: gnuplot defaults apply
      ! the panel charts are alone in their panel: several gauges or radars side by side, one pie or rose
      associate(panel => self%figure%panels(self%figure%current))
         if (allocated(panel%series)) then
            if (size(panel%series) > 0) then
               if (is_word(with, 'pie gauge radar rose parallelaxes spiderplot') .or. &
                   any(panel%series(1)%style%with == [WITH_PIE, WITH_GAUGE, WITH_RADAR, WITH_ROSE, WITH_PARALLELAXES, &
                                                       WITH_SPIDERPLOT])) then
                  if (with == 'pie' .or. with == 'rose' .or. panel%series(1)%style%with /= style_code(with)) then
                     call fail('plot: a pie, gauge, radar, rose, parallel axis or spider plot is alone in its panel '// &
                               '(several gauges, radars or axes side by side)', iostat, iomsg)
                     return
                  endif
               endif
            endif
         endif
      endassociate
      if (with == 'pie' .or. with == 'rose') then
         if (any(y < 0.0_R8P)) then
            call fail('plot: a '//with//' needs non-negative values', iostat, iomsg)
            return
         endif
      endif
      if (with == 'readout') then
         ! a line style may carry widths and sizes: a readout keeps its color only
         call self%figure%plot(x, y, title=title, with=with, lc=line%lc, format=format)
      elseif (with == 'circles') then
         if (allocated(fs)) then
            if (.not. fill_ok(fs)) return
         endif
         if (lcvar) deallocate(line%lc)
         call self%figure%plot(x, y, title=title, with=with, lc=line%lc, lw=line%lw, dt=line%dt, axes=axes, fs=fs, &
                               xlabels=xlabels, radius=widths, angles=arcs)
         if (lcvar) call color_last(point_colors, self)
      elseif (with == 'pie') then
         if (allocated(fs)) then
            if (.not. fill_ok(fs)) return
         endif
         call self%figure%plot(x, y, title=title, with=with, fs=fs, xlabels=xlabels, donut=hole)
      elseif (with == 'gauge') then
         if (allocated(fs)) then
            if (.not. fill_ok(fs)) return
         endif
         if (cells > 0_I4P) then
            if (.not. allocated(fs)) fs = 'solid'
            fs = fs//' segments '//int_str(int(cells, I8P))
         endif
         call self%figure%plot(x, y, title=title, with=with, lc=line%lc, fs=fs, format=format, scale=gauge_scale)
      elseif (with == 'radar' .or. with == 'rose') then
         if (allocated(fs)) then
            if (.not. fill_ok(fs)) return
         endif
         call self%figure%plot(x, y, title=title, with=with, lc=line%lc, lw=line%lw, fs=fs, xlabels=xlabels, &
                               linear=rose_linear)
      elseif (with == 'boxerrorbars' .or. with == 'boxxyerror') then
         if (allocated(fs)) then
            if (.not. fill_ok(fs)) return
         endif
         if (lcvar) deallocate(line%lc)
         call self%figure%plot(x, y, title=title, with=with, lc=line%lc, lw=line%lw, dt=line%dt, xlow=xlow, &
                               xhigh=xhigh, ylow=ylow, yhigh=yhigh, axes=axes, width=widths, fs=fs, xlabels=xlabels)
         if (lcvar) call color_last(point_colors, self)
      elseif (with == 'candlesticks' .or. with == 'financebars') then
         if (allocated(fs)) then
            if (.not. fill_ok(fs)) return
         endif
         if (lcvar) deallocate(line%lc)
         call self%figure%plot(x, y, title=title, with=with, lc=line%lc, lw=line%lw, dt=line%dt, ylow=ylow, &
                               yhigh=yhigh, close=closes, axes=axes, width=widths, fs=fs, xlabels=xlabels, &
                               whiskerbars=whisker)
         if (lcvar) call color_last(point_colors, self)
      elseif (with == 'vectors') then
         if (lcvar) deallocate(line%lc)
         call self%figure%plot(x, y, title=title, with=with, lc=line%lc, lw=line%lw, dt=line%dt, axes=axes, dx=xlow, &
                               dy=xhigh, head=heads, xlabels=xlabels)
         call head_last(item_head, item_head_fixed, item_head_system, self)
         if (lcvar) call color_last(point_colors, self)
         if (arrow_var) call arrow_styles_last(arrow_tags, arrow_z, self)
      elseif (with == 'arrows') then
         if (lcvar) deallocate(line%lc)
         call self%figure%plot(x, y, title=title, with=with, lc=line%lc, lw=line%lw, dt=line%dt, axes=axes, &
                               length=xlow, angle=xhigh, head=heads, xlabels=xlabels)
         call head_last(item_head, item_head_fixed, item_head_system, self)
         if (lcvar) call color_last(point_colors, self)
         if (arrow_var) call arrow_styles_last(arrow_tags, arrow_z, self)
      elseif (with == 'ellipses' .or. with == 'polygons') then
         if (allocated(fs)) then
            if (.not. fill_ok(fs)) return
         endif
         if (lcvar) deallocate(line%lc)
         call self%figure%plot(x, y, title=title, with=with, lc=line%lc, lw=line%lw, dt=line%dt, axes=axes, fs=fs, &
                               major=xlow, minor=xhigh, angle=ylow)
         if (lcvar) call color_last(point_colors, self)
      elseif (with == 'sectors') then
         if (allocated(fs)) then
            if (.not. fill_ok(fs)) return
         endif
         ! lc variable: each sector its row's color (color_last spreads them on the vertices)
         if (lcvar) deallocate(line%lc)
         if (nbar == 4_I4P) then
            call self%figure%plot(x, y, title=title, with=with, lc=line%lc, lw=line%lw, dt=line%dt, axes=axes, fs=fs, &
                                  angle=xlow, width=xhigh, origins=arcs)
         else
            call self%figure%plot(x, y, title=title, with=with, lc=line%lc, lw=line%lw, dt=line%dt, axes=axes, fs=fs, &
                                  angle=xlow, width=xhigh)
         endif
         if (lcvar) call color_last(point_colors, self)
      elseif (with == 'labels') then
         if (lcvar) deallocate(line%lc)
         call self%figure%plot(x, y, title=title, with=with, lc=line%lc, lw=line%lw, ps=line%ps, pt=line%pt, &
                               axes=axes, labels=xlabels, label=label_opts)
         if (lcvar) call color_last(point_colors, self)
         if (tic_col > 0_I4P .and. allocated(ticlabels)) then
            associate(panel => self%figure%panels(self%figure%current))
               if (size(ticlabels) == size(panel%series(size(panel%series))%x)) then
                  allocate(panel%series(size(panel%series))%xlabels(size(ticlabels)))
                  panel%series(size(panel%series))%xlabels = ticlabels
               endif
            endassociate
         endif
         if (rotate_var) then
            associate(panel => self%figure%panels(self%figure%current))
               panel%series(size(panel%series))%text_rotations = label_rotations
            endassociate
         endif
      elseif (with == 'parallelaxes' .or. with == 'spiderplot') then
         if (keyed .and. with == 'parallelaxes') then
            call fail('plot: key(N) names the rows of a spider plot', iostat, iomsg)
            return
         endif
         if (label_col > 0_I4P .and. .not. keyed) then
            call fail('plot: '//with//' takes key(N), not xtic(N)', iostat, iomsg)
            return
         endif
         ! gnuplot 6.0 reads one row of an array in a spider plot (spiderplot.dem's `Array1 using (Array1[i])`)
         if (with == 'spiderplot' .and. self%symbols%is_array(file) .and. size(x) > 1) then
            x = x(1:1)
            y = y(1:1)
         endif
         ! lc variable of parallel axes: a color per row (gnuplot's using Y:COLOR)
         if (lcvar) deallocate(line%lc)
         if (keyed) then
            call self%figure%plot(x, y, title=title, with=with, lc=line%lc, lw=line%lw, dt=line%dt, labels=xlabels, &
                                  at=at_x)
         else
            call self%figure%plot(x, y, title=title, with=with, lc=line%lc, lw=line%lw, dt=line%dt, at=at_x)
         endif
         if (lcvar) call color_last(point_colors, self)
      elseif (with == 'boxplot') then
         if (allocated(fs)) then
            if (.not. fill_ok(fs)) return
         endif
         if (label_col > 0_I4P) then
            call self%figure%plot(x, y, title=title, with=with, lc=line%lc, lw=line%lw, dt=line%dt, ps=line%ps, &
                                  axes=axes, width=widths, fs=fs, factors=xlabels)
            if (box_lcvar) then
               associate(panel => self%figure%panels(self%figure%current))
                  block
                     integer(I4P) :: last !< The boxplot series.
                     integer(I4P) :: base !< Linetype of the first factor.
                     integer(I4P) :: k    !< Factor counter.
                     integer(I4P) :: nf   !< Distinct factors.
                     integer(I4P) :: j    !< Earlier label counter.
                     logical      :: seen !< A label met before.

                     ! the factors are the distinct labels in their order of appearance (the boxes, made later)
                     nf = 0_I4P
                     do k = 1_I4P, size(xlabels, kind=I4P)
                        seen = .false.
                        do j = 1_I4P, k - 1_I4P
                           if (xlabels(j) == xlabels(k)) then
                              seen = .true.
                              exit
                           endif
                        enddo
                        if (.not. seen) nf = nf + 1_I4P
                     enddo
                     last = size(panel%series, kind=I4P)
                     base = last + panel%color_shift
                     if (item_lt > 0_I4P) base = item_lt
                     if (allocated(panel%series(last)%colors)) deallocate(panel%series(last)%colors)
                     allocate(panel%series(last)%colors(nf))
                     do k = 1_I4P, nf
                        panel%series(last)%colors(k) = default_color(base + k - 1_I4P, &
                                                                     self%figure%panels(self%figure%current)%linecolors)
                     enddo
                     if (nf > 0_I4P) panel%series(last)%style%color = trim(panel%series(last)%colors(1))
                  endblock
               endassociate
            endif
         else
            call self%figure%plot(x, y, title=title, with=with, lc=line%lc, lw=line%lw, dt=line%dt, ps=line%ps, &
                                  axes=axes, width=widths, fs=fs)
         endif
      elseif (with == 'filledcurves' .and. len(curve) > 0) then
         if (allocated(fs)) then
            if (.not. fill_ok(fs)) return
         endif
         call above_below_base(curve, base, allocated(ylow))
         ! the library stops on these: a script fails gracefully
         if ((index(curve, 'x') > 0 .or. index(curve, ' y') > 0) .and. (allocated(base) .or. allocated(ylow))) then
            call fail('plot: filledcurves x1, x2, y1, y2, x=V, xy= fill to the plot, a line or a point: not with y=V '// &
                      'nor a band', iostat, iomsg)
            return
         endif
         if ((index(curve, 'above') > 0 .or. index(curve, 'below') > 0) .and. &
             (index(curve, ' y') > 0 .or. index(curve, 'x=') > 0 .or. index(curve, 'x1=') > 0 .or. &
              index(curve, 'x2=') > 0)) then
            call fail('plot: filledcurves above and below apply to y=V and bands', iostat, iomsg)
            return
         endif
         if ((index(curve, 'above') > 0 .or. index(curve, 'below') > 0) .and. &
             .not. (allocated(base) .or. allocated(ylow))) then
            call fail('plot: filledcurves above and below need y=V or a band x:y1:y2', iostat, iomsg)
            return
         endif
         call self%figure%plot(x, y, title=title, with=with, lc=line%lc, lw=line%lw, dt=line%dt, ylow=ylow, axes=axes, &
                               base=base, fs=fs, xlabels=xlabels, curve=curve)
      elseif (with == 'histograms' .and. columns) then
         if (allocated(fs)) then
            if (.not. fill_ok(fs)) return
         endif
         if (lcvar) deallocate(line%lc)
         ! a column stack: the rows named by key(N) in the key; titled by columnhead, the stack's x tick label
         if (is_head .and. len(title) > 0) then
            block
               character(len=:), allocatable :: heads(:) !< The stack label on its first row.

               allocate(character(len=len(title)) :: heads(size(x)))
               heads(:) = ''
               if (size(x) > 0) heads(1) = title
               if (keyed) then
                  call self%figure%plot(x, y, title=title, with=with, lc=line%lc, lw=line%lw, dt=line%dt, axes=axes, &
                                        fs=fs, xlabels=heads, labels=xlabels)
               else
                  call self%figure%plot(x, y, title=title, with=with, lc=line%lc, lw=line%lw, dt=line%dt, axes=axes, &
                                        fs=fs, xlabels=heads)
               endif
            endblock
         elseif (keyed) then
            call self%figure%plot(x, y, title=title, with=with, lc=line%lc, lw=line%lw, dt=line%dt, axes=axes, fs=fs, &
                                  labels=xlabels)
         else
            call self%figure%plot(x, y, title=title, with=with, lc=line%lc, lw=line%lw, dt=line%dt, axes=axes, fs=fs)
         endif
         if (lcvar) call color_last(point_colors, self)
      elseif (with == 'boxes' .or. with == 'filledcurves' .or. with == 'histograms') then
         if (allocated(fs)) then
            if (.not. fill_ok(fs)) return
         endif
         if (lcvar) deallocate(line%lc)
         call self%figure%plot(x, y, title=title, with=with, lc=line%lc, lw=line%lw, dt=line%dt, ylow=ylow, axes=axes, &
                               width=widths, base=base, fs=fs, xlabels=xlabels, yhigh=yhigh)
         if (lcvar) call color_last(point_colors, self)
      elseif (lcvar .and. with == 'pm3d') then
         ! pm3d `lc rgb variable`: the packed colors on the item once its heights are read (pm3d_rgb_last)
         deallocate(line%lc)
         call self%figure%plot(x, y, title=title, with=with, lw=line%lw, dt=line%dt, axes=axes)
      elseif (lcvar) then
         ! the key sample and the default color of the item: its own, not the marker
         deallocate(line%lc)
         call self%figure%plot(x, y, title=title, with=with, lw=line%lw, dt=line%dt, ps=line%ps, xlow=xlow, &
                               xhigh=xhigh, ylow=ylow, yhigh=yhigh, axes=axes, pt=line%pt, xlabels=xlabels, &
                               colors=point_colors)
      else
         call self%figure%plot(x, y, title=title, with=with, lc=line%lc, lw=line%lw, dt=line%dt, ps=line%ps, &
                               xlow=xlow, xhigh=xhigh, ylow=ylow, yhigh=yhigh, axes=axes, pt=line%pt, xlabels=xlabels)
      endif
      if (len(palette_lc) > 0) call paint_last(line, palette_lc, self, zcolors)
      call mark_last
      call fill_last(cfill, fill_rgb, self, with)
      if (z_read) call attach_z(z3, row_sets)
      ! splot's circles: the radius does not widen the x autoscale (gnuplot's 3D autoscale takes the centres)
      if (z_read .and. with == 'circles') then
         associate(panel => self%figure%panels(self%figure%current))
            if (size(panel%series) > 0) then
               if (allocated(panel%series(size(panel%series))%xlow)) deallocate(panel%series(size(panel%series))%xlow)
               if (allocated(panel%series(size(panel%series))%xhigh)) &
                  deallocate(panel%series(size(panel%series))%xhigh)
            endif
         endassociate
      endif
      ! the tips of splot's vectors: z + dz (a 3D view projects them; a map view ignores them)
      if (z_read .and. dz_read .and. with == 'vectors') then
         associate(panel => self%figure%panels(self%figure%current))
            if (size(panel%series) > 0) then
               if (size(w3) == size(panel%series(size(panel%series))%x) .and. size(z3) == size(w3)) &
                  panel%series(size(panel%series))%ztips = z3 + w3
            endif
         endassociate
      endif
      if (zerr .and. z_read) then
         associate(panel => self%figure%panels(self%figure%current))
            if (size(zerr_lo) == size(panel%series(size(panel%series))%x)) then
               panel%series(size(panel%series))%zlow = zerr_lo
               panel%series(size(panel%series))%zhigh = zerr_hi
               panel%series(size(panel%series))%zerrorfill = .true.
               ! its fill: `set style fill`, then the item's `fs` (gnuplot's fill_properties; its border colors the line)
               panel%series(size(panel%series))%style%fill = panel%fill_default%fill
               panel%series(size(panel%series))%style%density = panel%fill_default%density
               panel%series(size(panel%series))%style%pattern = panel%fill_default%pattern
               panel%series(size(panel%series))%style%border = panel%fill_default%border
               if (allocated(panel%fill_default%border_color)) &
                  panel%series(size(panel%series))%style%border_color = panel%fill_default%border_color
               if (allocated(fs)) then
                  block
                     character(len=:), allocatable :: bad !< Unknown word (none: checked by fill_ok).

                     if (.not. fill_ok(fs)) return
                     call fill_style(fs, panel%series(size(panel%series))%style, bad)
                  endblock
               endif
            endif
         endassociate
      endif
      if (lcvar .and. with == 'pm3d' .and. z_read) then
         associate(panel => self%figure%panels(self%figure%current))
            if (size(rgb_packed) == size(panel%series(size(panel%series))%x)) then
               panel%series(size(panel%series))%zvalues = rgb_packed
               panel%series(size(panel%series))%zvalues_rgb = .true.
            endif
         endassociate
      elseif (rgb_lines .and. z_read) then
         ! `lc rgb variable` lines: their packed colors kept for an implicit pm3d surface (gnuplot's)
         associate(panel => self%figure%panels(self%figure%current))
            if (size(rgb_packed) == size(panel%series(size(panel%series))%x)) &
               panel%series(size(panel%series))%rgb_values = rgb_packed
         endassociate
      endif
      ! smooth csplines|acsplines of splot: each scan smoothed in 3D
      if (z_read .and. smooth3d_on()) then
         associate(panel => self%figure%panels(self%figure%current))
            if (size(panel%series) > 0) then
               if (size(w3) == size(panel%series(size(panel%series))%x)) &
                  call smooth_scans3d(panel%series(size(panel%series)), w3, smooth3d, self%samples, &
                                      [axis_span(panel%xaxis, panel%series(size(panel%series))%x), &
                                       axis_span(panel%yaxis, panel%series(size(panel%series))%y), &
                                       axis_span(panel%zaxis, panel%series(size(panel%series))%z)])
            endif
         endassociate
      endif
      if (binned) then
         ! the autoscale spans the outer bin edges and y = 0, as gnuplot
         associate(panel => self%figure%panels(self%figure%current))
            panel%series(size(panel%series))%spanned = .true.
            panel%series(size(panel%series))%span = [bin_edges(1), bin_edges(2), 0.0_R8P, 0.0_R8P]
         endassociate
      endif
      ! `for [i=A:*]`: the first item without a valid point ends the iteration, and is not drawn (gnuplot)
      if (size(levels) > 0) then
         if (any(levels%forever)) then
            if (.not. self%figure%panels(self%figure%current)%last_drawable()) then
               call self%figure%panels(self%figure%current)%drop_last
               call iteration_end(levels, self)
               if (i > size(tokens, kind=I4P)) exit
               i = i + 1_I4P
               cycle
            endif
         endif
      endif
      if (size(levels) > 0) then
         if (next_values(iomsg, iostat, levels, self)) then
            i = item_start
            cycle
         endif
         call iteration_end(levels, self)
      endif
      if (i > size(tokens, kind=I4P)) exit
      i = i + 1_I4P
   enddo
   if (size(functions) > 0) then
      call sample_functions(functions, own_range, own_set, self, sharpens, slots, yfunctions)
      ! the `filledcurves y=V` base of the filled functions, one per sample
      block
         integer(I4P) :: k !< Function.

         do k = 1_I4P, size(functions, kind=I4P)
            if (ieee_is_nan(own_base(k))) cycle
            associate(series => self%figure%panels(self%figure%current)%series(slots(k)))
               if (allocated(series%x)) then
                  if (allocated(series%ylow)) deallocate(series%ylow)
                  allocate(series%ylow(size(series%x)))
                  series%ylow = own_base(k)
               endif
            endassociate
         enddo
      endblock
   endif
   if (self%table) then
      ! `set table`: the points as text, nothing drawn
      call write_table(self, iostat, iomsg)
      return
   endif
   if (self%multiplot) self%advance_pending = .true.
   ! a multiplot on the standard output is printed once, complete, at unset multiplot (as gnuplot); files are rewritten
   ! at each plot, so that a watched page shows the panels done so far
   if (self%multiplot .and. self%output == '-') return
   if (size(self%watches) > 0 .and. .not. splot_mode) then
      ! the hits on the curves as drawn (their ranges first), labelled for this plot when asked (a module procedure:
      ! nvfortran 26.9's fort1 crashed on this code inside plot_items)
      call watch_output(self, iostat, iomsg)
      return
   endif
   call save_output(self, iostat, iomsg)
   contains
      pure function smooth3d_on() result(yes)
      !< Whether the splot item is smoothed in 3D.
      logical :: yes !< Smoothed.

      yes = .false.
      if (allocated(smooth3d)) yes = len(smooth3d) > 0
      endfunction smooth3d_on

      subroutine splot_columns
      !< splot's using fields made plot's: the third, z, apart in `zfield` (read after the others as the last column,
      !< `z_read`), the others the style's plot fields in their order, `spec` rewritten so (labels read their text field
      !< from it). gnuplot's defaults: 1:2:3 (1:2:3:4 labels, 1:2:3:4:5:6 vectors); a single data column is z, x and y the
      !< point and scan numbers (`scan_numbers`); `with image` takes x:y:value (z 0) or x:y:z:value; the z delta of
      !< vectors is read apart in `wfield` (`dz_read`), as the acsplines weights. A matrix becomes rows x y z
      !< (`matrix_rows`), but a `matrix with image` without using stays plot's image of a matrix. `lc palette` colors by z
      !< unless a column follows the plot fields.
      character(len=:), allocatable        :: parts(:) !< The fields as written.
      character(len=:), allocatable        :: zspec    !< The z field as written.
      character(len=:), allocatable        :: rest     !< The plot fields.
      type(expression_object), allocatable :: zfields(:) !< The z field parsed.
      integer(I4P)                         :: n        !< Fields.
      integer(I4P)                         :: needed   !< Plot fields of the style with a color column.
      integer(I4P)                         :: k        !< Field counter.
      logical                              :: image_style !< An image style.

      image_style = with == 'image' .or. with == 'rgbimage' .or. with == 'rgbalpha'
      ! smooth csplines and acsplines: the item's scans smoothed in 3D (gnuplot's gen_3d_splines), lines only
      smooth3d = ''
      if (filter == 'csplines' .or. filter == 'acsplines') then
         if (with == 'lines') smooth3d = filter
         filter = ''
      endif
      if (len(filter) > 0 .or. binned .or. hull > 0_I4P .or. zsort_item) then
         call fail('splot: smooth csplines and acsplines apply to splot; the other smoothings, bins, hulls and '// &
                   'zsort to plot', iostat, iomsg)
         return
      endif
      if (is_matrix) then
         if (image_style .and. .not. allocated(fields)) return
         call matrix_rows
         if (iostat /= 0_I4P) return
      endif
      if (.not. allocated(fields)) then
         ux = 1_I4P
         if (pseudo == 0_I4P) then
            ! the columns of the data
            call load_data(self, data, file, iostat, iomsg, skip=skip)
            if (iostat /= 0_I4P) return
            loaded = file
            loaded_skip = skip
            call register_file(self, file)
            call data%default_using(ux, uy)
         endif
         if (ux == 0_I4P) then
            one_column3d = .true.
            spec = '1:1:1'
         else
            select case (with)
            case ('labels')
               spec = '1:2:3:4'
            case ('vectors')
               spec = '1:2:3:4:5:6'
            case default
               spec = '1:2:3'
               ! spherical and cylindrical data of two columns: a radius of 1 (gnuplot's)
               if (self%mapping /= 0_I4P .and. pseudo == 0_I4P) then
                  if (data%leading_cells() == 2_I4P) spec = '1:2:(1)'
               endif
            endselect
         endif
      endif
      call using_parts(spec, parts)
      n = size(parts, kind=I4P)
      if (with == 'image' .and. n == 3_I4P) then
         zspec = '(0)'
         rest = trim(parts(1))//':'//trim(parts(2))//':'//trim(parts(3))
      elseif (n == 2_I4P .and. self%mapping /= 0_I4P .and. pseudo /= 3_I4P) then
         ! spherical and cylindrical data: a radius of 1 when not given (gnuplot's)
         zspec = '(1)'
         rest = trim(parts(1))//':'//trim(parts(2))
      elseif (n == 1_I4P .and. pseudo == 0_I4P) then
         ! one field: the height, at the point number in its scan and the scan number in its dataset (gnuplot's
         ! `using 1` of splot: x $0, y $-1)
         zspec = trim(parts(1))
         rest = trim(parts(1))//':'//trim(parts(1))
         one_column3d = .true.
      elseif (n < 3_I4P) then
         call fail('splot: using needs x:y:z, found "'//spec//'"', iostat, iomsg)
         return
      else
         zspec = trim(parts(3))
         rest = trim(parts(1))//':'//trim(parts(2))
         do k = 4_I4P, n
            ! the z delta of vectors (the sixth field) is the 3D view's
            if (with == 'vectors' .and. k == 6_I4P) cycle
            ! the weights of acsplines (the fourth field), read apart
            if (smooth3d == 'acsplines' .and. k == 4_I4P) cycle
            rest = rest//':'//trim(parts(k))
         enddo
      endif
      ! pm3d: a fourth field is the color of the points (gnuplot's color from a column), read as lc palette z's; so is
      ! `lc variable` (gnuplot's pm3d takes its column as a palette value, not a linetype)
      if (with == 'pm3d' .and. allocated(line%lc)) then
         if (line%lc == LC_VARIABLE) line%lc = LC_PALETTE_Z
      endif
      if (with == 'pm3d' .and. n >= 4_I4P .and. .not. allocated(line%lc)) line%lc = LC_PALETTE_Z
      ! lc palette (z): the z as the color column, unless the item gives one after its plot fields; so is pm3d's lc rgb
      ! variable (gnuplot's pm3d takes the heights as the colors without a fourth field)
      if (allocated(line%lc)) then
         if (with == 'pm3d' .and. line%lc == LC_RGB_VARIABLE) then
            if (word_count(replace_colons(rest)) < 3_I4P) rest = rest//':'//zspec
         elseif (line%lc == LC_PALETTE_Z) then
            needed = 3_I4P + merge(1_I4P, 0_I4P, ps_var) + merge(1_I4P, 0_I4P, pt_var) + &
                     merge(1_I4P, 0_I4P, with == 'labels') + &
                     merge(1_I4P, 0_I4P, rotate_var) + merge(2_I4P, 0_I4P, with == 'vectors')
            if (word_count(replace_colons(rest)) < needed) rest = rest//':'//zspec
         endif
      endif
      spec = rest
      if (len(sampled) > 0 .and. pseudo /= 4_I4P) then
         call parse_using(spec, fields, iostat, iomsg, self%figure%panels(self%figure%current)%degrees, self%symbols, &
                          sampled=sampled, host=self)
         if (iostat == 0_I4P) call parse_using(zspec, zfields, iostat, iomsg, &
                                               self%figure%panels(self%figure%current)%degrees, self%symbols, &
                                               sampled=sampled, host=self)
      else
         call parse_using(spec, fields, iostat, iomsg, self%figure%panels(self%figure%current)%degrees, self%symbols, host=self)
         if (iostat == 0_I4P) call parse_using(zspec, zfields, iostat, iomsg, &
                                               self%figure%panels(self%figure%current)%degrees, self%symbols, host=self)
      endif
      if (iostat /= 0_I4P) then
         iomsg = 'splot: '//iomsg
         return
      endif
      if (image_style) return
      zfield = zfields(1)
      z_read = .true.
      ! the weights of acsplines: the fourth field, 1 without
      if (len(smooth3d) > 0) then
         if (smooth3d == 'acsplines' .and. n >= 4_I4P) then
            call parse_using(trim(parts(4)), zfields, iostat, iomsg, self%figure%panels(self%figure%current)%degrees, &
                             self%symbols, host=self)
         else
            call parse_using('(1)', zfields, iostat, iomsg, self%figure%panels(self%figure%current)%degrees, &
                             self%symbols, host=self)
         endif
         if (iostat /= 0_I4P) then
            iomsg = 'splot: '//iomsg
            return
         endif
         wfield = zfields(1)
      elseif (with == 'vectors' .and. n >= 6_I4P) then
         if (len(sampled) > 0 .and. pseudo /= 4_I4P) then
            call parse_using(trim(parts(6)), zfields, iostat, iomsg, self%figure%panels(self%figure%current)%degrees, &
                             self%symbols, sampled=sampled, host=self)
         else
            call parse_using(trim(parts(6)), zfields, iostat, iomsg, self%figure%panels(self%figure%current)%degrees, &
                             self%symbols, host=self)
         endif
         if (iostat /= 0_I4P) then
            iomsg = 'splot: '//iomsg
            return
         endif
         wfield = zfields(1)
         dz_read = .true.
      endif
      endsubroutine splot_columns

      subroutine matrix_rows
      !< A splot matrix as generated rows `x y z`, a block per matrix row (gnuplot's scans): x the column number and y
      !< the row number from 0, or (`nonuniform`) the first row and column of the file.
      real(R8P),        allocatable :: zm(:,:) !< The matrix (column, row).
      character(len=:), allocatable :: problem !< Matrix problem.
      character(len=:), allocatable :: buffer  !< Rows.
      integer(I4P)                  :: used    !< Its length used.
      integer(I4P)                  :: c       !< Column.
      integer(I4P)                  :: r       !< Row.
      integer(I4P)                  :: c0      !< First value column.
      real(R8P)                     :: xv      !< Abscissa.
      real(R8P)                     :: yv      !< Ordinate.

      call load_data(self, data, file, iostat, iomsg, skip=skip)
      if (iostat /= 0_I4P) return
      loaded = file
      loaded_skip = skip
      call register_file(self, file)
      call data%matrix(set_index, zm, problem)
      if (len(problem) > 0) then
         call fail('splot: '//problem//' in "'//file//'"', iostat, iomsg)
         return
      endif
      if (size(zm) == 0) then
         call fail('splot: no values in "'//file//'"', iostat, iomsg)
         return
      endif
      c0 = merge(2_I4P, 1_I4P, nonuniform)
      used = 0_I4P
      do r = c0, size(zm, 2, kind=I4P)
         ! gnuplot's every on a matrix: its points the columns, its lines the rows (indices from 0)
         if (.not. kept_index(r - c0, every(2), every(4), every(6))) cycle
         yv = real(r - 1_I4P, R8P)
         if (nonuniform) yv = zm(1, r)
         do c = c0, size(zm, 1, kind=I4P)
            if (.not. kept_index(c - c0, every(1), every(3), every(5))) cycle
            xv = real(c - 1_I4P, R8P)
            if (nonuniform) xv = zm(c, 1)
            call append_text(buffer, used, gnuplot_real(xv)//' '//gnuplot_real(yv)//' '//gnuplot_real(zm(c, r))// &
                             new_line('a'))
         enddo
         call append_text(buffer, used, new_line('a'))
      enddo
      generated = ''
      if (used > 0_I4P) generated = buffer(1:used)
      is_matrix = .false.
      pseudo = 4_I4P
      loaded = ''
      ! the every and index clauses applied: the rows read as they are
      every = [1_I4P, 1_I4P, 0_I4P, 0_I4P, -1_I4P, -1_I4P]
      set_index = -1_I4P
      endsubroutine matrix_rows

      pure function kept_index(n, increment, first, last) result(kept)
      !< Whether index `n` (from 0) is kept by an every clause: from `first` to `last` (-1 the end) by `increment`.
      integer(I4P), intent(in) :: n         !< Index.
      integer(I4P), intent(in) :: increment !< Increment.
      integer(I4P), intent(in) :: first     !< First index.
      integer(I4P), intent(in) :: last      !< Last index, -1 for the end.
      logical                  :: kept      !< Kept.

      kept = n >= first
      if (kept .and. last >= 0_I4P) kept = n <= last
      if (kept .and. increment > 1_I4P) kept = mod(n - first, increment) == 0_I4P
      endfunction kept_index

      subroutine attach_z(heights, marks)
      !< The heights and scans of the splot item, on its series: the scans are the runs of points between the breaks,
      !< each in its dataset; a function's first `grid_rows` scans its grid.
      real(R8P),    intent(in) :: heights(:) !< Heights.
      integer(I4P), intent(in) :: marks(:)   !< Dataset of each row, -1 at the breaks.
      integer(I4P)              :: last  !< The item's series.
      integer(I4P)              :: n     !< Scans.
      integer(I4P)              :: r     !< Row.
      integer(I4P)              :: under !< Linetype of the underside (hidden3d).
      integer(I4P), allocatable :: bounds(:,:) !< Scans: first and last point.
      integer(I4P), allocatable :: sets(:)     !< Their datasets.
      logical                   :: explicit    !< The item's color given (`lc ...`).

      allocate(bounds(2, size(heights)), sets(size(heights)))
      n = 0_I4P
      do r = 1_I4P, size(heights, kind=I4P)
         if (marks(r) < 0_I4P) cycle
         if (r == 1_I4P) then
            n = n + 1_I4P
            bounds(1, n) = r
            sets(n) = marks(r)
         elseif (marks(r - 1_I4P) < 0_I4P) then
            n = n + 1_I4P
            bounds(1, n) = r
            sets(n) = marks(r)
         endif
         bounds(2, n) = r
      enddo
      associate(panel => self%figure%panels(self%figure%current))
         last = size(panel%series, kind=I4P)
         if (last == 0_I4P) return
         if (size(panel%series(last)%x) /= size(heights)) return
         call set_heights(panel%series(last), heights, bounds(:, 1:n), sets(1:n), &
                          merge(grid_rows, n, grid_rows > 0_I4P .and. grid_rows <= n), pseudo /= 3_I4P)
         ! set mapping: the data's theta:phi:r or theta:z:r made x, y, z (gnuplot's get_3ddata), not a function's
         if (self%mapping /= 0_I4P .and. pseudo /= 3_I4P) call map_points(panel%series(last), self%mapping, &
                                                                         panel%degrees)
         ! set hidden3d: the underside in the linetype `offset` after the item's, a linetype reserved for it (gnuplot)
         ! (an explicit color, `lc ...`, colors the underside too: gnuplot's LP_EXPLICIT_COLOR)
         if (panel%view3d%hidden3d .and. panel%view3d%hidden_offset /= 0_I4P) then
            explicit = .false.
            if (allocated(line%lc)) explicit = len_trim(line%lc) > 0
            if (.not. explicit) then
               under = last + panel%color_shift + panel%view3d%hidden_offset
               if (under > 0_I4P) then
                  panel%series(last)%back_color = default_color(under, panel%linecolors)
               elseif (under == 0_I4P) then
                  ! linetype 0 (`offset -1` of the first item): gnuplot's LT_AXIS, gray
                  panel%series(last)%back_color = '#808080'
               else
                  panel%series(last)%back_color = '#000000'
               endif
            endif
            panel%color_shift = panel%color_shift + 1_I4P
         endif
         panel%series(last)%no_contours = item_nocontours
         panel%series(last)%no_hidden = item_nohidden
         panel%series(last)%contour_labels = item_contour_labels
         if (item_contour_labels) panel%series(last)%text_boxed = index(label_opts, 'boxed') > 0
         panel%series(last)%no_surface = item_nosurface
         ! set dgrid3d: the data (not a function's samples) gridded, gnuplot's grid_nongrid_data
         ! a mask is never gridded (gnuplot's opt_out_of_dgrid3d)
         if (panel%dgrid3d%on .and. pseudo /= 3_I4P .and. .not. item_nogrid .and. &
             panel%series(last)%style%with /= WITH_MASK) call grid_series(panel%series(last), panel%dgrid3d)
      endassociate
      endsubroutine attach_z

      subroutine table_item
      !< A data item `with table`: its rows written now as text where `set table` sends them (gnuplot's layout).
      type(expression_object), allocatable :: used(:)  !< `using` fields, none for the leading numeric cells.
      character(len=:), allocatable        :: lines    !< Rows written.
      character(len=:), allocatable        :: old      !< Datablock before.
      logical                              :: found    !< Datablock found.
      integer(I4P)                         :: unit     !< File unit.
      logical                              :: markdown !< A Markdown table.
      logical                              :: header   !< The first row of each dataset is a header.
      character(len=:), allocatable        :: heads(:) !< The `using` fields as written, a Markdown table's header.

      if (allocated(fields)) then
         used = fields
      else
         allocate(used(0))
      endif
      markdown = table_md .or. self%table_markdown
      call split_using(spec, heads)
      ! the header row as gnuplot reads one; a Markdown table also takes it from `columnheader` and `set datafile
      ! columnheaders` (its column names)
      header = any(used%name_count() > 0_I4P)
      if (markdown) header = header .or. title_column >= 0_I4P .or. self%autotitle == 'columnhead' .or. &
                             self%column_headers .or. head_skipped
      header = header .or. data%header_row
      if (has_table_if) then
         call data%table_lines(used, set_index, every, header, self%table_sep, is_datablock(self%table_file), lines, &
                               condition=table_if, markdown=markdown, titles=heads, host=self)
      else
         call data%table_lines(used, set_index, every, header, self%table_sep, is_datablock(self%table_file), lines, &
                               markdown=markdown, titles=heads, host=self)
      endif
      if (is_datablock(self%table_file)) then
         call self%symbols%string_of(self%table_file, old, found)
         if (.not. found) old = ''
         call self%symbols%set_string(self%table_file, old//lines)
      elseif (len(lines) == 0) then
         return
      elseif (self%table_file == '-') then
         write(output_unit, '(A)') lines(1:len(lines) - 1)
      else
         open(newunit=unit, file=self%table_file, position='append', action='write', iostat=iostat)
         if (iostat /= 0_I4P) then
            call fail('set table: cannot write "'//self%table_file//'"', iostat, iomsg)
            return
         endif
         write(unit, '(A)') lines(1:len(lines) - 1)
         close(unit)
      endif
      endsubroutine table_item

      function next_number(v) result(ok)
      !< The number token after `i` into `v`, advancing `i`; fails the plot if there is none.
      real(R8P), intent(out) :: v  !< Number.
      logical                :: ok !< Read.

      ok = .false.
      v = 0.0_R8P
      i = i + 1_I4P
      if (i > size(tokens, kind=I4P)) then
         call fail('plot: a number is expected after "'//tokens(i - 1_I4P)%text//'"', iostat, iomsg)
         return
      endif
      if (.not. to_number(tokens(i)%text, v)) then
         call fail('plot: a number is expected, found "'//tokens(i)%text//'"', iostat, iomsg)
         return
      endif
      ok = .true.
      endfunction next_number

      function variable_lc() result(yes)
      !< Whether the item's line color is `lc [rgb] variable`.
      logical :: yes !< The color column marker.

      yes = .false.
      if (allocated(line%lc)) yes = line%lc == LC_VARIABLE .or. line%lc == LC_RGB_VARIABLE
      endfunction variable_lc

      function palette_z_lc() result(yes)
      !< Whether the item's color is `lc|tc palette z`.
      logical :: yes !< Palette color by the last column.

      yes = .false.
      if (allocated(line%lc)) yes = line%lc == LC_PALETTE_Z
      endfunction palette_z_lc

      function item_arrow_style() result(ok)
      !< `as N` or `arrowstyle N` of vectors and arrows (token `i` the keyword): the heads, fill, size, color and width
      !< of `set style arrow N`, as gnuplot.
      logical      :: ok !< Success.
      integer(I4P) :: n  !< Style number.
      integer(I4P) :: j  !< Style counter.

      ok = .false.
      if (i < size(tokens, kind=I4P)) then
         if (tokens(i + 1_I4P)%text == 'variable' .or. tokens(i + 1_I4P)%text == 'var') then
            ! a style per arrow, from the column after the vector's (gnuplot `arrowstyle variable`)
            i = i + 1_I4P
            arrow_var = .true.
            ok = .true.
            return
         endif
      endif
      if (.not. next_integer(tokens, i, n, iostat, iomsg, self%symbols, host=self)) return
      ok = .true.
      if (.not. allocated(self%arrow_styles)) return
      do j = 1_I4P, size(self%arrow_styles, kind=I4P)
         if (self%arrow_styles(j)%tag /= n) cycle
         associate(style => self%arrow_styles(j))
            heads = heads//' '//trim(merge('nohead  ', 'head    ', style%head == 0_I4P))
            if (style%head == 2_I4P) heads = heads//' backhead'
            if (style%head == 3_I4P) heads = heads//' heads'
            if (any(trim(style%fill) == ['filled  ', 'noborder'])) then
               heads = heads//' filled'
            else
               heads = heads//' nofilled'
            endif
            item_head = 0.0_R8P
            item_head_fixed = style%fixed
            if (style%length > 0.0_R8P) then
               item_head = [style%length, style%angle]
               item_head_system = style%length_system
            endif
            if (allocated(style%color)) then
               if (len(style%color) > 0) line%lc = style%color
            endif
            line%lw = style%lw
         endassociate
         exit
      enddo
      endfunction item_arrow_style

      subroutine mark_last
      !< The series just added: the axis of its text labels (`ytic(N)`, ...) and its point interval.
      integer(I4P) :: last !< Series just added.
      integer(I4P) :: kpt  !< Linetype of the default point type.

      associate(panel => self%figure%panels(self%figure%current))
         last = size(panel%series, kind=I4P)
         if (last < 1_I4P) return
         panel%series(last)%label_axis = label_axis
         if (panel%series(last)%style%with == WITH_SPIDERPLOT) then
            ! the group, a key entry, and the polygon color and width of the group's first item
            panel%series(last)%spider_group = spider_group
            panel%series(last)%spider_key = keyentry
            if (allocated(line%lc)) then
               if (len(line%lc) > 0) then
                  if (line%lc(1:1) /= '*') panel%series(last)%spider_color = line%lc
               endif
            endif
            if (allocated(line%lw)) panel%series(last)%spider_lw = line%lw
         endif
         ! gnuplot's xtic(..): a blank label still a tick
         panel%series(last)%blank_ticks = label_col > 0_I4P .and. .not. keyed
         if (label_col2 > 0_I4P .and. allocated(labels2)) then
            if (size(labels2) == size(panel%series(last)%x)) then
               panel%series(last)%label_axis2 = label_axis2
               allocate(panel%series(last)%xlabels2(size(labels2)))
               panel%series(last)%xlabels2 = labels2
            endif
         endif
         ! gnuplot's default point type: the item's linetype, cycling every 15
         if (panel%series(last)%style%pointtype < 0_I4P) then
            select case (panel%series(last)%style%with)
            case (WITH_POINTS, WITH_LINESPOINTS, WITH_YERRORBARS, WITH_XERRORBARS, WITH_XYERRORBARS, &
                  WITH_YERRORLINES, WITH_XERRORLINES, WITH_XYERRORLINES)
               kpt = last + panel%color_shift
               if (line%ptdef > 0_I4P) kpt = line%ptdef
               panel%series(last)%style%pointtype = modulo(kpt - 1_I4P, 15_I4P) + 1_I4P
            case (WITH_LABELS)
               ! the point of labels (`with labels point`): pt 1 whatever the item's linetype, as gnuplot 6.0
               panel%series(last)%style%pointtype = 1_I4P
            endselect
         endif
         if (allocated(line%pi)) panel%series(last)%pointinterval = line%pi
         if (allocated(line%pn)) panel%series(last)%pointnumber = line%pn
         panel%series(last)%ellipse_units = ellipse_units
         ! a keyentry takes the linetype of the next item without using it up, as gnuplot
         if (keyentry .or. item_uncounted) panel%color_shift = panel%color_shift - 1_I4P
         panel%series(last)%noautoscale = item_noauto
         panel%series(last)%masked = item_mask
         ! a mask is not drawn: its key entry is its title alone (gnuplot's)
         panel%series(last)%key_blank = panel%series(last)%key_blank .or. panel%series(last)%style%with == WITH_MASK
         panel%series(last)%key_mid_palette = surface_item
         panel%series(last)%crisp = surface_item
         if (allocated(point_sizes)) then
            if (size(point_sizes) == size(panel%series(last)%x)) panel%series(last)%point_sizes = point_sizes
         endif
         if (allocated(point_types)) then
            if (size(point_types) == size(panel%series(last)%x)) panel%series(last)%point_types = point_types
         endif
         panel%series(last)%hypertext = hypertext
         ! the points of labels in the item's lc, black without one (gnuplot); the text in its tc
         if (panel%series(last)%style%with == WITH_LABELS .and. allocated(line%lc)) then
            if (len(line%lc) > 0) then
               if (line%lc(1:1) /= '*') panel%series(last)%point_color = line%lc
            endif
         endif
         ! a keyentry of labels, or of no style: no sample, as gnuplot 6.0; of a text, the text the sample
         if (keyentry_blank .or. (keyentry .and. .not. with_given)) panel%series(last)%style%color = 'none'
         if (len(keyentry_text) > 0) panel%series(last)%key_text = keyentry_text
         panel%series(last)%gnuplot_sample = .true.
         panel%series(last)%title_plain = auto_title .or. plain_item
         panel%series(last)%title_auto = auto_title
         ! for LaTeX (gnuplot's texify_title): a data file's automatic title escaped, a function's in math
         if (auto_title .and. self%term_name == 'cairolatex' .and. allocated(panel%series(last)%title)) &
            panel%series(last)%title = latex_title(panel%series(last)%title, is_function)
         panel%series(last)%title_at = title_at
         panel%series(last)%title_justify = title_justify
         panel%series(last)%title_xy = title_xy
         if (allocated(line%pt_char)) panel%series(last)%style%point_char = line%pt_char
         if (allocated(point_tc) .and. panel%series(last)%style%with /= WITH_LABELS) &
            panel%series(last)%text_color = point_tc
         panel%series(last)%font = item_font
      endassociate
      endsubroutine mark_last

      function bins_option() result(ok)
      !< The `bins` option at token `i` (`word`), advancing `i` past its value: `bins[=N]`, `binrange [LO:HI]`,
      !< `binwidth=W`, `binvalue=sum|avg` (the last three after `bins`, as gnuplot); fails the plot if malformed.
      logical                       :: ok    !< Read.
      character(len=:), allocatable :: text  !< Value text.
      character(len=:), allocatable :: name  !< Option name.
      real(R8P)                     :: v     !< Number.
      integer(I4P)                  :: colon !< Range separator.

      ok = .false.
      if (is_function) then
         call fail('plot: bins apply to data files, not to the function "'//written//'"', iostat, iomsg)
         return
      endif
      name = word
      if (index(word, '=') > 0) name = word(1:index(word, '=') - 1)
      if (name /= 'bins' .and. .not. binned) then
         call fail('plot: '//name//' follows bins', iostat, iomsg)
         return
      endif
      select case (name)
      case ('bins')
         if (len(filter) > 0) then
            call fail('plot: bins and smooth '//filter//': not both', iostat, iomsg)
            return
         endif
         binned = .true.
         if (index(word, '=') == 0) then
            ! bins alone: set samples bins; else the = may be its own token
            if (i >= size(tokens, kind=I4P)) then
               ok = .true.
               return
            endif
            if (index(tokens(i + 1_I4P)%text, '=') /= 1) then
               ok = .true.
               return
            endif
         endif
         if (.not. value_text(tokens, text)) return
         if (verify(text, '0123456789+-') /= 0 .or. scan(text, '0123456789') == 0 .or. len(text) > 9) then
            call fail('plot: bins=N needs an integer, found "'//text//'"', iostat, iomsg)
            return
         endif
         read(text, *) nbins
         ! gnuplot: not positive means set samples
         if (nbins <= 0_I4P) nbins = self%samples
      case ('binrange')
         if (i >= size(tokens, kind=I4P)) then
            call fail('plot: binrange needs [LO:HI]', iostat, iomsg)
            return
         endif
         i = i + 1_I4P
         text = tokens(i)%text
         colon = index(text, ':', kind=I4P)
         if (tokens(i)%kind /= TOKEN_RANGE .or. colon == 0_I4P) then
            call fail('plot: binrange needs [LO:HI]', iostat, iomsg)
            return
         endif
         ! numbers or constant expressions (`binrange [xlow:xhigh]`)
         block
            character(len=:), allocatable :: message !< Not a constant.
            integer(I4P)                  :: status  !< Constant status.
            integer(I4P)                  :: e       !< End.
            character(len=:), allocatable :: piece   !< An end's text.

            do e = 1_I4P, 2_I4P
               if (e == 1_I4P) then
                  piece = trim(adjustl(text(1:colon - 1_I4P)))
               else
                  piece = trim(adjustl(text(colon + 1_I4P:)))
               endif
               if (.not. to_number(piece, binrange(e))) then
                  status = 1_I4P
                  if (len(piece) > 0) call self%symbols%constant(piece, binrange(e), status, message, host=self)
                  if (status /= 0_I4P) then
                     call fail('plot: binrange needs two numbers, found "['//text//']"', iostat, iomsg)
                     return
                  endif
               endif
            enddo
         endblock
      case ('binwidth')
         if (.not. value_text(tokens, text)) return
         if (.not. to_number(text, v)) then
            call fail('plot: binwidth=W needs a number, found "'//text//'"', iostat, iomsg)
            return
         endif
         if (.not. v > 0.0_R8P) then
            call fail('plot: binwidth must be positive', iostat, iomsg)
            return
         endif
         binwidth = v
      case default
         if (.not. (keyword(name, 'binvalue', 6_I4P))) then
            call fail('plot: unsupported option "'//word//'"', iostat, iomsg)
            return
         endif
         if (.not. value_text(tokens, text)) return
         if (text /= 'sum' .and. text /= 'avg') then
            call fail('plot: expecting binvalue={sum|avg}', iostat, iomsg)
            return
         endif
         binavg = text == 'avg'
      endselect
      ok = .true.
      endfunction bins_option

      function value_text(toks, text) result(ok)
      !< The value of the option `word` at token `i` written NAME=VALUE, the = and the value glued to the name or in
      !< tokens of their own, advancing `i` past it; fails the plot if there is none.
      type(token_object),            intent(in)  :: toks(:) !< Command tokens.
      character(len=:), allocatable, intent(out) :: text    !< Value.
      logical                                    :: ok      !< Read.

      ok = .false.
      text = ''
      if (index(word, '=') > 0) then
         text = word(index(word, '=') + 1:)
      elseif (i < size(toks, kind=I4P)) then
         if (index(toks(i + 1_I4P)%text, '=') == 1) then
            i = i + 1_I4P
            text = toks(i)%text(2:)
         endif
      endif
      if (len(text) == 0 .and. i < size(toks, kind=I4P)) then
         if (index(word, '=') > 0 .or. toks(i)%text == '=') then
            i = i + 1_I4P
            text = toks(i)%text
         endif
      endif
      if (len(text) == 0) then
         call fail('plot: '//word//' needs =VALUE', iostat, iomsg)
         return
      endif
      ok = .true.
      endfunction value_text

      subroutine image_item
      !< An image item: the values of a `matrix` file, or `using x:y:z` (default 1:2:3) gathered on a regular grid.
      real(R8P), allocatable        :: points(:,:) !< Values of the `using` fields (local: nvfortran 26.9 breaks the
                                                   !< column sections of the host's `values` allocated here).
      real(R8P), allocatable        :: z(:,:)      !< Grid values.
      real(R8P), allocatable        :: xs(:)       !< Pixel centre abscissae.
      real(R8P), allocatable        :: ys(:)       !< Pixel centre ordinates.
      character(len=:), allocatable :: problem     !< Grid problem.

      if (.not. has_title .and. self%autotitle == 'file') then
         call item_auto_title(text, tokens(item_first)%first, tokens(item_first)%last, tokens(title_to)%last, &
                              written, quote, shown_spec, using, title)
      endif
      if (is_matrix) then
         if (allocated(fields)) then
            call fail('plot: a matrix item takes no using', iostat, iomsg)
            return
         endif
         call data%matrix(set_index, z, problem)
         if (len(problem) > 0) then
            call fail('plot: '//problem//' in "'//file//'"', iostat, iomsg)
            return
         endif
         if (size(z) == 0) then
            call fail('plot: no values in "'//file//'"', iostat, iomsg)
            return
         endif
         if (nonuniform) then
            ! the first row (its first value ignored) the x of the columns, the first column the y of the rows
            if (size(z, 1) < 2 .or. size(z, 2) < 2) then
               call fail('plot: a nonuniform matrix needs its x row, its y column and values in "'//file//'"', iostat, &
                         iomsg)
               return
            endif
            xs = z(2:, 1)
            ys = z(1, 2:)
            if (.not. (even(xs) .and. even(ys))) then
               call fail('plot: image of a nonuniform matrix: evenly spaced x and y increasing are expected (the '// &
                         'pixels of uneven ones are not supported)', iostat, iomsg)
               return
            endif
            call self%figure%image(z(2:, 2:), xs, ys, title=title, smooth=item_smooth)
            return
         endif
         if (any(every /= [1_I4P, 1_I4P, 0_I4P, 0_I4P, -1_I4P, -1_I4P])) then
            ! gnuplot's every on a matrix: the columns kept as the points, the rows as the blocks, at their places
            block
               real(R8P), allocatable :: sub(:,:) !< Submatrix.

               call matrix_every(z, every, sub, xs, ys)
               if (size(sub) == 0) then
                  call fail('plot: every leaves no values of "'//file//'"', iostat, iomsg)
                  return
               endif
               call self%figure%image(sub, xs, ys, title=title, smooth=item_smooth)
            endblock
            return
         endif
         call self%figure%image(z, title=title, smooth=item_smooth)
         return
      endif
      if (with /= 'image') then
         call rgb_item
         return
      endif
      if (.not. allocated(fields)) fields = plain_columns([1_I4P, 2_I4P, 3_I4P])
      if (size(fields) /= 3) then
         call fail('plot: image needs using x:y:z (or a matrix file)', iostat, iomsg)
         return
      endif
      call data%table(fields, set_index, every, points, host=self)
      call regular_grid(points(:, 1), points(:, 2), points(:, 3), xs, ys, z, problem)
      if (len(problem) > 0) then
         call fail('plot: image of "'//file//'": '//problem, iostat, iomsg)
         return
      endif
      call self%figure%image(z, xs, ys, title=title, smooth=item_smooth)
      endsubroutine image_item

      pure function even(v) result(yes)
      !< Whether `v` increases by an even step (one value: even).
      real(R8P), intent(in) :: v(:) !< Values.
      logical               :: yes  !< Even and increasing.
      real(R8P)             :: step !< First step.

      yes = .true.
      if (size(v) < 2) return
      step = v(2) - v(1)
      yes = step > 0.0_R8P .and. all(abs((v(2:) - v(:size(v) - 1)) - step) <= 1.0e-9_R8P * abs(step) * size(v))
      endfunction even

      subroutine rgb_item
      !< An `rgbimage` (`using x:y:r:g:b`) or `rgbalpha` (`x:y:r:g:b:a`) item on a regular grid, the components scaled
      !< from [0:rgbmax] to [0:255].
      real(R8P), allocatable        :: points(:,:) !< Values of the `using` fields (local: see `image_item`).
      real(R8P), allocatable        :: c(:,:,:) !< Channels on the grid (4, column, row).
      real(R8P), allocatable        :: z(:,:)   !< One channel on the grid.
      real(R8P), allocatable        :: xs(:)    !< Pixel centre abscissae.
      real(R8P), allocatable        :: ys(:)    !< Pixel centre ordinates.
      character(len=:), allocatable :: problem  !< Grid problem.
      integer(I4P)                  :: m        !< Channels read.
      integer(I4P)                  :: k        !< Channel counter.

      m = merge(4_I4P, 3_I4P, with == 'rgbalpha')
      if (.not. allocated(fields)) fields = plain_columns([(k, k = 1_I4P, m + 2_I4P)])
      if (size(fields) /= m + 2_I4P .and. size(fields) /= 3) then
         call fail('plot: '//with//' needs using x:y:r:g:b'//trim(merge(':a', '  ', m == 4_I4P))//' or x:y:argb', &
                   iostat, iomsg)
         return
      endif
      call data%table(fields, set_index, every, points, host=self)
      if (size(fields) == 3) then
         ! one 32-bit ARGB value per pixel (gnuplot's): its bytes the channels, the alpha inverted (gnuplot's "alpha
         ! channel convention": AA = 0 opaque), on the 0-255 scale whatever rgbmax
         block
            real(R8P), allocatable :: unpacked(:,:) !< x, y, r, g, b, a.
            integer(I8P)           :: argb          !< Packed value.
            integer(I4P)           :: r             !< Row counter.

            allocate(unpacked(size(points, 1), 6))
            unpacked(:, 1:2) = points(:, 1:2)
            do r = 1_I4P, size(points, 1, kind=I4P)
               if (.not. ieee_is_finite(points(r, 3))) then
                  unpacked(r, 3:6) = points(r, 3)
                  cycle
               endif
               argb = iand(int(points(r, 3), I8P), int(z'FFFFFFFF', I8P))
               unpacked(r, 3) = real(iand(shiftr(argb, 16), 255_I8P), R8P)
               unpacked(r, 4) = real(iand(shiftr(argb, 8), 255_I8P), R8P)
               unpacked(r, 5) = real(iand(argb, 255_I8P), R8P)
               unpacked(r, 6) = real(255_I8P - iand(shiftr(argb, 24), 255_I8P), R8P)
            enddo
            unpacked(:, 3:6) = unpacked(:, 3:6) * (self%rgbmax / 255.0_R8P)
            ! an assignment, not move_alloc, in a block (nvfortran 26.9)
            points = unpacked
         endblock
      endif
      do k = 1_I4P, m
         call regular_grid(points(:, 1), points(:, 2), points(:, 2_I4P + k) * (255.0_R8P / self%rgbmax), xs, ys, z, &
                           problem)
         if (len(problem) > 0) then
            call fail('plot: '//with//' of "'//file//'": '//problem, iostat, iomsg)
            return
         endif
         if (k == 1_I4P) then
            allocate(c(4, size(z, 1), size(z, 2)))
            c(4, :, :) = 255.0_R8P
         endif
         c(k, :, :) = z
      enddo
      call self%figure%rgbimage(c(1, :, :), c(2, :, :), c(3, :, :), xs, ys, title=title, alpha=c(4, :, :))
      endsubroutine rgb_item

      function fill_ok(words) result(ok)
      !< Whether the fill style `words` are understood; fails the plot if not.
      character(len=*), intent(in)  :: words !< Fill style words.
      logical                       :: ok    !< Understood.
      type(style_object)            :: probe !< Style the words are tried on.
      character(len=:), allocatable :: bad   !< Unknown word.

      call fill_style(words, probe, bad)
      ok = len(bad) == 0
      if (.not. ok) call fail('plot: unsupported fill style "'//bad//'"', iostat, iomsg)
      endfunction fill_ok

   endsubroutine plot_items

endmodule foresight_script_plot
