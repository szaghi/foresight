!< foresight_script_binary, binary, sparse, matrix-header and mesh item loaders.
module foresight_script_binary
!< foresight_script_binary, binary, sparse, matrix-header and mesh item loaders.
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
public :: binary_items
public :: sparse_items
public :: matrix_header_items
public :: mesh_items
public :: unroll_meshes
public :: unroll_item
public :: binary_item_bytes
public :: regular_grid
public :: binary_type_name
public :: inline_binary

contains
   subroutine binary_items(self, tokens, three_d, items, iostat, iomsg)
   !< The `plot` tokens with each gnuplot binary array (`'file' binary array=(W,H)|WxH [record=...] [format='%uchar...']
   !< [flipx] [flipy] [flip=x|y] [dx=DX] [dy=DY] [origin=(X,Y)] [skip=N] [endian=little|big]`) read into a datablock,
   !< one line per pixel: its fields (as the format: one specifier for every field, else one per field) then x and y
   !< (pixel i, j at origin + (i dx, j dy), the first scan line at the bottom unless flipped); the item's `using`
   !< prefixed by these x:y columns, or `using x:y:1:...:N` (N fields: rgbimage 3, rgbalpha 4, else the format's); a
   !< splot's (`three_d`) by x:y:(0), its pixels at z 0 (gnuplot's). `center=(X,Y)` moves the image's natural centre
   !< there; `rotation=A` (`rotate`, `rot`; A in radians, `Ad` degrees, `Api` multiples of pi) turns the pixels about
   !< that centre, or about the origin when `origin=` is given, as gnuplot's; an angle off the right ones makes each
   !< pixel a polygon of its four corners (`with polygons`, colored by its value through the palette, or by its packed
   !< RGB), as gnuplot draws rotated images. A splot's image in a 3D view (not the map) is drawn the same, each pixel a
   !< 3D polygon (`lc rgb variable`, the palette's color of its value over the set cbrange): in the xy plane at the z of
   !< `center=(X,Y,Z)` or `origin=(X,Y,Z)`, or turned by `perpendicular=(PX,PY,PZ)` (gnuplot's rotation_matrix_3D: the
   !< image's normal along that vector), as gnuplot's df_readbinary.
   class(script_state),            intent(inout) :: self      !< Interpreter.
   type(token_object),              intent(in)    :: tokens(:) !< Items tokens.
   logical,                         intent(in)    :: three_d   !< A splot.
   type(token_object), allocatable, intent(out)   :: items(:)  !< Tokens, binary files as datablocks.
   integer(I4P),                    intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable,   intent(out)   :: iomsg     !< Error message.
   character(len=:), allocatable                  :: word      !< Option word.
   character(len=:), allocatable                  :: value     !< Option value.
   character(len=:), allocatable                  :: format    !< Field formats.
   character(len=:), allocatable                  :: lines     !< Datablock text.
   character(len=:), allocatable                  :: bytes     !< File content.
   character(len=:), allocatable                  :: name      !< Datablock name.
   character(len=:), allocatable                  :: style     !< The item's style.
   character(len=8)                               :: kinds(64) !< Field types.
   real(R8P)                                      :: step(2)   !< Pixel size.
   real(R8P)                                      :: origin(2) !< First pixel position.
   real(R8P)                                      :: centre(2) !< Centre of the image (`center=`).
   real(R8P)                                      :: angle     !< Rotation [rad].
   real(R8P)                                      :: rot(2, 2) !< Rotation matrix.
   real(R8P)                                      :: half(2, 2) !< Half pixel vectors, rotated (column each).
   logical                                        :: origin_set !< origin= given.
   logical                                        :: centre_set !< center= given.
   logical                                        :: dy_set    !< dy= given.
   logical                                        :: polygons  !< Pixels as polygons (an angle off the right ones).
   logical                                        :: solid3d   !< Pixels as 3D polygons (a splot's image in a 3D view).
   logical                                        :: perp_set  !< perpendicular= given.
   real(R8P)                                      :: perp(3)   !< The image's normal (`perpendicular=`).
   real(R8P)                                      :: pmat(3, 3) !< gnuplot's rotation_matrix_3D of it.
   real(R8P)                                      :: lift      !< z of center= or origin= (a splot's).
   integer(I4P)                                   :: quarter   !< Right angle multiple, -1 if none.
   real(R8P)                                      :: v         !< A value read.
   integer(I4P)                                   :: shape(2)  !< Pixels across and up.
   integer(I4P)                                   :: nkinds    !< Field types given.
   integer(I4P)                                   :: nfields   !< Fields per pixel.
   integer(I4P)                                   :: skip      !< Header bytes.
   integer(I4P)                                   :: pos       !< Byte position.
   integer(I4P)                                   :: k, j, q, f, c !< Counters.
   integer(I4P)                                   :: last      !< Item end.
   integer(I4P)                                   :: u         !< File unit.
   integer(I4P)                                   :: nbytes    !< File size.
   logical                                        :: flip(2)   !< Flipped x, y.
   logical                                        :: big       !< Big endian.
   logical                                        :: has_using !< The item has its using.
   logical                                        :: array_set !< array= given.
   logical                                        :: one_dim   !< array=W, one dimension (a 2D plot's x generated).
   logical                                        :: record_set !< record= given.
   logical                                        :: matrix    !< gnuplot's matrix binary (`binary` alone, `matrix`).
   integer(I4P), allocatable                      :: records(:) !< Record lengths (`record=N1:N2:...`).
   integer(I4P), allocatable                      :: skips(:)  !< Bytes skipped before each record (`skip=S1:S2:...`).
   real(R8P), allocatable                         :: origins(:,:) !< Each record's origin (3, record): `origin=(..):(..)`.
   integer(I4P)                                   :: ev(6)     !< An array's every: point and line increments, starts,
                                                               !< ends (-1 the last).
   integer(I4P)                                   :: every_at  !< Token of its `every`, 0 for none.
   logical                                        :: swapped   !< The scan's first dimension along y (`scan=yx`,
                                                               !< `transpose`).
   type(token_object)                             :: t         !< New token.
   character(len=:), allocatable                  :: filetype  !< `filetype=`: png, or empty for raw data.
   character(len=:), allocatable                  :: png_bytes !< A PNG's pixels, RGBA bytes from its bottom row.

   iostat = 0_I4P
   iomsg = ''
   allocate(items(0))
   k = 1_I4P
   do while (k <= size(tokens, kind=I4P))
      if (.not. (tokens(k)%kind == TOKEN_WORD .and. tokens(k)%text == 'binary' .and. size(items) > 0)) then
         call push(items, tokens(k))
         k = k + 1_I4P
         cycle
      endif
      ! the options
      shape = 0_I4P
      step = 1.0_R8P
      origin = 0.0_R8P
      centre = 0.0_R8P
      angle = 0.0_R8P
      origin_set = .false.
      centre_set = .false.
      perp_set = .false.
      perp = [0.0_R8P, 0.0_R8P, 1.0_R8P]
      lift = 0.0_R8P
      dy_set = .false.
      flip = .false.
      big = .false.
      skip = 0_I4P
      format = ''
      array_set = .false.
      one_dim = .false.
      record_set = .false.
      matrix = .false.
      if (allocated(records)) deallocate(records)
      allocate(records(0))
      if (allocated(skips)) deallocate(skips)
      allocate(skips(0))
      if (allocated(origins)) deallocate(origins)
      allocate(origins(3, 0))
      filetype = ''
      swapped = .false.
      k = k + 1_I4P
      do while (k <= size(tokens, kind=I4P))
         if (tokens(k)%kind /= TOKEN_WORD) exit
         word = tokens(k)%text
         value = ''
         ! an option written with blanks about its `=` (`center = (63.5,63.5,50)`): its tokens joined
         if (index(word, '=') == 0 .and. k + 1_I4P < size(tokens, kind=I4P)) then
            if (is_word(word, 'center centre array record origin dx dy dz dt format skip endian rotation rotate rot '// &
                        'flip filetype scan perp perpendicular') .and. tokens(k + 1_I4P)%text == '=') then
               k = k + 2_I4P
               word = word//'='//tokens(k)%text
            endif
         endif
         if (index(word, '=') > 0) then
            value = word(index(word, '=') + 1:)
            word = word(1:index(word, '=') - 1)
         endif
         ! a parenthesized value written with blanks, `center=( 64,201 )`: its tokens joined
         if (len(value) > 0) then
            if (value(1:1) == '(' .and. index(value, ')') == 0) then
               do while (k < size(tokens, kind=I4P))
                  k = k + 1_I4P
                  value = value//tokens(k)%text
                  if (index(tokens(k)%text, ')') > 0) exit
               enddo
            endif
         endif
         select case (word)
         case ('center', 'centre')
            ! x, y and a splot's z (the plane of the image)
            value = strip_parentheses(value)
            if (count([(value(q:q) == ',', q = 1_I4P, len(value, kind=I4P))]) >= 2) then
               read(value, *, iostat=iostat) centre, lift
            else
               read(value, *, iostat=iostat) centre
            endif
            if (iostat /= 0_I4P) then
               call fail('plot: binary center=(X,Y) expected', iostat, iomsg)
               return
            endif
            centre_set = .true.
         case ('rotation', 'rotate', 'rot')
            ! radians, `d` degrees, `pi` multiples of pi (gnuplot's)
            if (len(value) > 2) then
               if (value(len(value) - 1:) == 'pi') then
                  if (len(value) == 2) then
                     v = 1.0_R8P
                  elseif (.not. to_number(value(1:len(value) - 2), v)) then
                     call fail('plot: binary rotation=A expected', iostat, iomsg)
                     return
                  endif
                  angle = v * acos(-1.0_R8P)
                  k = k + 1_I4P
                  cycle
               endif
            endif
            if (len(value) > 1) then
               if (value(len(value):) == 'd') then
                  if (.not. to_number(value(1:len(value) - 1), v)) then
                     call fail('plot: binary rotation=A expected', iostat, iomsg)
                     return
                  endif
                  angle = v * acos(-1.0_R8P) / 180.0_R8P
                  k = k + 1_I4P
                  cycle
               endif
            endif
            if (.not. to_number(value, v)) then
               call fail('plot: binary rotation=A expected', iostat, iomsg)
               return
            endif
            angle = v
         case ('matrix')
            matrix = .true.
         case ('array', 'record')
            array_set = array_set .or. word == 'array'
            record_set = record_set .or. word == 'record'
            ! a record list N1:N2:... (gnuplot's consecutive records)
            if (word == 'record' .and. index(value, ':') > 0) then
               call record_list(value)
               if (iostat /= 0_I4P) return
               shape = [maxval(records), 1_I4P]
               k = k + 1_I4P
               cycle
            endif
            ! (W,H) or WxH, or W alone (one line)
            value = strip_parentheses(value)
            do q = 1_I4P, len(value, kind=I4P)
               if (value(q:q) == 'x' .or. value(q:q) == ',' .or. value(q:q) == ':') value(q:q) = ' '
            enddo
            shape = 1_I4P
            one_dim = index(trim(adjustl(value)), ' ') == 0
            if (.not. one_dim) then
               read(value, *, iostat=iostat) shape
            else
               read(value, *, iostat=iostat) shape(1)
            endif
            if (iostat /= 0_I4P .or. any(shape < 1_I4P)) then
               call fail('plot: binary '//word//'=(W,H) expected', iostat, iomsg)
               return
            endif
         case ('format')
            format = value
            if (len(format) > 1) then
               if (scan(format(1:1), '"'//"'") > 0) format = format(2:len(format) - 1)
            endif
         case ('flipx', 'flipy')
            flip(merge(1, 2, word == 'flipx')) = .true.
         case ('transpose')
            ! the scan's dimensions exchanged (gnuplot's: scan=yx)
            swapped = .not. swapped
         case ('scan')
            ! scan=xy (the default) or yx: the first (fastest) dimension of the array along x or y
            if (value /= 'xy' .and. value /= 'yx') then
               call fail('plot: binary scan=xy or scan=yx expected (2D arrays)', iostat, iomsg)
               return
            endif
            swapped = value == 'yx'
         case ('flip')
            if (index(value, 'x') > 0) flip(1) = .true.
            if (index(value, 'y') > 0) flip(2) = .true.
         case ('dx', 'dy', 'dt')
            ! dt, gnuplot's step of the generated coordinate in polar mode (theta): dx
            if (word == 'dt') word = 'dx'
            if (.not. to_number(value, v)) then
               call fail('plot: binary '//word//'=D expected', iostat, iomsg)
               return
            endif
            step(merge(1, 2, word == 'dx')) = v
            ! dx alone: dy the same (gnuplot's)
            if (word == 'dx' .and. .not. dy_set) step(2) = v
            if (word == 'dy') dy_set = .true.
         case ('origin')
            ! a list, one origin per record: origin=(X1,Y1[,Z1]):(X2,Y2[,Z2]):...
            if (index(value, '):(') > 0) then
               call origin_list(value)
               if (iostat /= 0_I4P) return
               origin = origins(1:2, 1)
               lift = origins(3, 1)
               origin_set = .true.
               k = k + 1_I4P
               cycle
            endif
            value = strip_parentheses(value)
            if (count([(value(q:q) == ',', q = 1_I4P, len(value, kind=I4P))]) >= 2) then
               read(value, *, iostat=iostat) origin, lift
            else
               read(value, *, iostat=iostat) origin
            endif
            if (iostat /= 0_I4P) then
               call fail('plot: binary origin=(X,Y) expected', iostat, iomsg)
               return
            endif
            origin_set = .true.
         case ('skip')
            ! a list, the bytes skipped before each record: skip=S1:S2:...
            if (index(value, ':') > 0) then
               block
                  character(len=:), allocatable :: list !< The list with a final colon.
                  integer(I4P)                  :: a, b, n !< Field start, end, value.

                  list = value//':'
                  a = 1_I4P
                  do while (a <= len(list, kind=I4P))
                     b = a + index(list(a:), ':', kind=I4P) - 1_I4P
                     read(list(a:b - 1), *, iostat=iostat) n
                     if (iostat /= 0_I4P .or. n < 0_I4P) then
                        call fail('plot: binary skip=S1:S2:... expected', iostat, iomsg)
                        return
                     endif
                     skips = [skips, n]
                     a = b + 1_I4P
                  enddo
                  skip = skips(1)
               endblock
            else
               read(value, *, iostat=iostat) skip
               if (iostat /= 0_I4P) then
                  call fail('plot: binary skip=N expected', iostat, iomsg)
                  return
               endif
            endif
         case ('endian')
            ! little, big, default (the machine's, little) or swap (the other one)
            big = value == 'big' .or. value == 'swap'
         case ('filetype')
            ! a PNG image (gnuplot through libgd), named or recognized by its extension (`auto`)
            filetype = value
            if (filetype == 'auto') then
               filetype = ''
               if (index(items(size(items))%text, '.', back=.true.) > 0) filetype = &
                  items(size(items))%text(index(items(size(items))%text, '.', back=.true.) + 1:)
               if (filetype == 'PNG') filetype = 'png'
            endif
            if (filetype == 'EDF' .or. filetype == 'ehf') filetype = 'edf'
            if (filetype == 'edf') then
               call edf_header(items(size(items))%text)
               if (iostat /= 0_I4P) return
            elseif (filetype /= 'png') then
               call fail('plot: binary filetype='//value//' is not supported (png, edf and raw arrays)', iostat, iomsg)
               return
            endif
         case ('perp', 'perpendicular')
            ! the normal of the image's plane, splot only (gnuplot's)
            if (.not. three_d) then
               call fail('plot: binary perpendicular= applies to splot', iostat, iomsg)
               return
            endif
            value = strip_parentheses(value)
            read(value, *, iostat=iostat) perp
            if (iostat /= 0_I4P) then
               call fail('plot: binary perpendicular=(PX,PY,PZ) expected', iostat, iomsg)
               return
            endif
            perp_set = .true.
         case default
            exit
         endselect
         k = k + 1_I4P
      enddo
      ! a PNG: its size the array, its pixels four unsigned bytes red, green, blue, alpha (gnuplot's libgd reader),
      ! from the bottom row up
      if (filetype == 'png') then
         block
            integer(I4P), allocatable :: rgba(:,:,:) !< Pixels (channel, column, row from the top).
            integer(I4P)              :: row, col, at2 !< Counters.

            call png_read(items(size(items))%text, rgba, iostat, iomsg)
            if (iostat /= 0_I4P) then
               iomsg = 'plot: '//iomsg
               return
            endif
            shape = [size(rgba, 2, kind=I4P), size(rgba, 3, kind=I4P)]
            allocate(character(len=4 * shape(1) * shape(2)) :: png_bytes)
            at2 = 0_I4P
            do row = shape(2), 1_I4P, -1_I4P
               do col = 1_I4P, shape(1)
                  png_bytes(at2 + 1:at2 + 4) = achar(rgba(1, col, row))//achar(rgba(2, col, row))// &
                                               achar(rgba(3, col, row))//achar(rgba(4, col, row))
                  at2 = at2 + 4_I4P
               enddo
            enddo
            array_set = .true.
            one_dim = .false.
            format = '%uchar%uchar%uchar%uchar'
            skip = 0_I4P
         endblock
      endif
      ! gnuplot's matrix binary: no array, record nor format given (or `matrix`)
      if (.not. (array_set .or. record_set .or. len(format) > 0)) matrix = .true.
      if (matrix) then
         call matrix_block(tokens, k)
         if (iostat /= 0_I4P) return
         k = last_of_item(tokens, k) + 1_I4P
         cycle
      endif
      ! general binary records, as text lines of their fields (no coordinates generated): no array, or a record
      ! drawn as anything but an image
      if (.not. array_set) then
         if (.not. record_set .or. .not. is_word(item_style(tokens, k), 'image rgbimage rgbalpha')) then
            call records_block(tokens, k)
            if (iostat /= 0_I4P) return
            k = last_of_item(tokens, k) + 1_I4P
            cycle
         endif
      endif
      if (any(shape < 1_I4P)) then
         call fail('plot: binary needs array=(W,H) (raw arrays only)', iostat, iomsg)
         return
      endif
      ! the rotation: a right angle (within 1e-3 rad, gnuplot's rotate=3.1415) exact, so the pixels stay a grid
      quarter = nint(angle / (0.5_R8P * acos(-1.0_R8P)), I4P)
      if (abs(angle - real(quarter, R8P) * 0.5_R8P * acos(-1.0_R8P)) < 1.0e-3_R8P) then
         select case (modulo(quarter, 4_I4P))
         case (0_I4P)
            rot = reshape([1.0_R8P, 0.0_R8P, 0.0_R8P, 1.0_R8P], [2, 2])
         case (1_I4P)
            rot = reshape([0.0_R8P, 1.0_R8P, -1.0_R8P, 0.0_R8P], [2, 2])
         case (2_I4P)
            rot = reshape([-1.0_R8P, 0.0_R8P, 0.0_R8P, -1.0_R8P], [2, 2])
         case default
            rot = reshape([0.0_R8P, -1.0_R8P, 1.0_R8P, 0.0_R8P], [2, 2])
         endselect
         polygons = .false.
      else
         rot = reshape([cos(angle), sin(angle), -sin(angle), cos(angle)], [2, 2])
         polygons = .true.
      endif
      half(:, 1) = matmul(rot, [0.5_R8P * step(1), 0.0_R8P])
      half(:, 2) = matmul(rot, [0.0_R8P, 0.5_R8P * step(2)])
      ! the item: its style and using, up to the next comma
      last = k - 1_I4P
      has_using = .false.
      style = ''
      ev = [1_I4P, 1_I4P, 0_I4P, 0_I4P, -1_I4P, -1_I4P]
      every_at = 0_I4P
      do q = k, size(tokens, kind=I4P)
         if (tokens(q)%kind == TOKEN_COMMA) exit
         last = q
         if (tokens(q)%kind == TOKEN_WORD .and. keyword(tokens(q)%text, 'using', 1_I4P)) has_using = .true.
         if (tokens(q)%kind == TOKEN_WORD .and. keyword(tokens(q)%text, 'with', 1_I4P) .and. &
             q < size(tokens, kind=I4P)) style = style_name(tokens(q + 1_I4P)%text)
         if (tokens(q)%kind == TOKEN_WORD .and. keyword(tokens(q)%text, 'every', 2_I4P) .and. &
             q < size(tokens, kind=I4P)) then
            every_at = q
            block
               character(len=:), allocatable :: list !< The clause with a final colon.
               integer(I4P)                  :: a, b, n, e !< Field start, end, value, field.

               list = tokens(q + 1_I4P)%text//':'
               a = 1_I4P
               e = 0_I4P
               do while (a <= len(list, kind=I4P) .and. e < 6_I4P)
                  b = a + index(list(a:), ':', kind=I4P) - 1_I4P
                  e = e + 1_I4P
                  if (b > a) then
                     read(list(a:b - 1), *, iostat=iostat) n
                     if (iostat /= 0_I4P) then
                        call fail('plot: binary every: integers expected, found "'//tokens(q + 1_I4P)%text//'"', &
                                  iostat, iomsg)
                        return
                     endif
                     ev(e) = n
                  endif
                  a = b + 1_I4P
               enddo
            endblock
         endif
      enddo
      ! pixels as polygons for the image styles only: other styles take the turned points
      if (.not. is_word(style, 'image rgbimage rgbalpha')) polygons = .false.
      ! a splot's image in a 3D view: its pixels 3D polygons, turned by perpendicular= (gnuplot's rotation_matrix_3D)
      solid3d = three_d .and. is_word(style, 'image rgbimage rgbalpha') .and. &
                (perp_set .or. polygons .or. .not. self%figure%panels(self%figure%current)%view3d%map)
      if (solid3d) polygons = .true.
      pmat = reshape([1.0_R8P, 0.0_R8P, 0.0_R8P, 0.0_R8P, 1.0_R8P, 0.0_R8P, 0.0_R8P, 0.0_R8P, 1.0_R8P], [3, 3])
      block
         real(R8P) :: c1 !< |p|.
         real(R8P) :: c2 !< |p| in the xy plane.
         real(R8P) :: sc !< Scale.

         c1 = norm2(perp)
         c2 = norm2(perp(1:2))
         if (.not. (c1 < 1.0e-9_R8P .or. c2 < 1.0e-4_R8P * c1)) then
            sc = 1.0_R8P / (c1 * c2)
            ! gnuplot's P[i][j], row i: pmat(i, j)
            pmat(1, :) = [perp(1) * perp(3) * sc, -perp(2) * c1 * sc, perp(1) * c2 * sc]
            pmat(2, :) = [perp(2) * perp(3) * sc, perp(1) * c1 * sc, perp(2) * c2 * sc]
            pmat(3, :) = [-c2 * c2 * sc, 0.0_R8P, perp(3) * c2 * sc]
         endif
      endblock
      ! the field types: %type each (one for every field)
      nkinds = 0_I4P
      q = 1_I4P
      do while (q <= len(format, kind=I4P) .and. nkinds < size(kinds, kind=I4P))
         if (format(q:q) /= '%') then
            q = q + 1_I4P
            cycle
         endif
         j = q + 1_I4P
         do while (j <= len(format, kind=I4P))
            if (format(j:j) == '%') exit
            j = j + 1_I4P
         enddo
         nkinds = nkinds + 1_I4P
         kinds(nkinds) = binary_type_name(format(q + 1:j - 1))
         q = j
      enddo
      if (nkinds == 0_I4P) then
         ! gnuplot's default: floats
         nkinds = 1_I4P
         kinds(1) = 'float'
      endif
      ! gnuplot's %*type: a field read and skipped
      nfields = count([(kinds(q)(1:1) /= '*', q = 1_I4P, nkinds)])
      if (nkinds == 1_I4P) then
         select case (style)
         case ('rgbimage')
            nfields = 3_I4P
         case ('rgbalpha')
            nfields = 4_I4P
         case default
            nfields = 1_I4P
         endselect
         ! one specifier for every field: as many fields as the using reads (`format='%uchar' using
         ! ($1+$2+$3)/3`: 3 bytes a pixel, gnuplot's)
         do q = k, last
            if (q > k) then
               if (tokens(q - 1_I4P)%kind == TOKEN_WORD .and. keyword(tokens(q - 1_I4P)%text, 'using', 1_I4P)) &
                  nfields = max(nfields, highest_column(tokens(q)%text))
            endif
         enddo
      endif
      ! the bytes (a PNG's pixels already read)
      if (filetype == 'png') then
         bytes = png_bytes ! (not move_alloc: nvfortran gives a deferred-length TO a wrong length, #3 bug 22)
         deallocate(png_bytes)
      else
         open(newunit=u, file=items(size(items))%text, access='stream', form='unformatted', action='read', &
              status='old', iostat=iostat)
         if (iostat /= 0_I4P) then
            call fail('plot: cannot open "'//items(size(items))%text//'"', iostat, iomsg)
            return
         endif
         inquire(unit=u, size=nbytes)
         allocate(character(len=max(nbytes, 0)) :: bytes)
         if (nbytes > 0) read(u, iostat=iostat) bytes
         close(u)
      endif
      pos = skip + 1_I4P
      ! the text in a buffer sized for the widest numbers (a concatenation per value would be quadratic)
      block
         character(len=32)             :: cell   !< A value written.
         character(len=:), allocatable :: buffer !< Datablock text.
         integer(I4P)                  :: row    !< Scan line.
         integer(I4P)                  :: col    !< Pixel in it.
         integer(I4P)                  :: at     !< Characters written.
         integer(I4P)                  :: w      !< Width of a value.

         real(R8P)                     :: fv(64) !< Fields of a pixel.
         real(R8P)                     :: p(2)   !< Pixel centre.
         real(R8P)                     :: cnat(2) !< Natural centre.
         integer(I4P)                  :: corner !< Corner counter.
         real(R8P), parameter          :: SIGNS(2, 4) = reshape([-1.0_R8P, -1.0_R8P, 1.0_R8P, -1.0_R8P, 1.0_R8P, &
                                                                 1.0_R8P, -1.0_R8P, 1.0_R8P], [2, 4]) !< Corners.

         allocate(character(len=int(shape(1), I8P) * shape(2) * (nfields + 6_I4P) * 26_I8P * &
                                merge(5_I8P, 1_I8P, polygons) + 1_I8P) :: buffer)
         at = 0_I4P
         cnat = 0.5_R8P * step * real(shape - 1_I4P, R8P)
         do row = 0_I4P, merge(shape(1), shape(2), swapped) - 1_I4P
            do col = 0_I4P, merge(shape(2), shape(1), swapped) - 1_I4P
               if (nkinds == 1_I4P) then
                  do f = 1_I4P, nfields
                     call read_field(trim(kinds(1)), v)
                     if (iostat /= 0_I4P) return
                     fv(f) = v
                  enddo
               else
                  ! the format's fields in order, the skipped ones (%*type) read and dropped
                  f = 0_I4P
                  do c = 1_I4P, nkinds
                     if (kinds(c)(1:1) == '*') then
                        call read_field(trim(kinds(c)(2:)), v)
                     else
                        call read_field(trim(kinds(c)), v)
                        f = f + 1_I4P
                        fv(f) = v
                     endif
                     if (iostat /= 0_I4P) return
                  enddo
               endif
               ! every: the pixel read, kept by its column and scan line in the file
               if (every_at > 0_I4P) then
                  if (.not. (keep(col, ev(1), ev(3), ev(5)) .and. keep(row, ev(2), ev(4), ev(6)))) cycle
               endif
               ! the pixel centre: about the natural centre moved to center=, about the origin with origin=, else
               ! about the natural centre (gnuplot's)
               ! scan=yx: the file's fastest index along y (array= and the steps stay x, y), each scan
               ! dimension's direction kept (EDF's rows downward: the slow one)
               if (swapped) then
                  p = step * real([merge(shape(1) - 1_I4P - row, row, flip(2)), &
                                   merge(shape(2) - 1_I4P - col, col, flip(1))], R8P)
               else
                  p = step * real([merge(shape(1) - 1_I4P - col, col, flip(1)), &
                                   merge(shape(2) - 1_I4P - row, row, flip(2))], R8P)
               endif
               if (centre_set) then
                  p = matmul(rot, p - cnat) + centre
               elseif (origin_set) then
                  p = matmul(rot, p) + origin
               else
                  p = matmul(rot, p - cnat) + cnat + origin
               endif
               do corner = 1_I4P, merge(4_I4P, 1_I4P, polygons)
                  do f = 1_I4P, nfields
                     write(cell, '(ES24.16E3)') fv(f)
                     w = len_trim(adjustl(cell), kind=I4P)
                     buffer(at + 1:at + w + 1) = trim(adjustl(cell))//' '
                     at = at + w + 1_I4P
                  enddo
                  if (solid3d) then
                     ! the corner from the image's reference (its centre, or its first pixel with origin=), turned by
                     ! perpendicular= and moved to the centre or origin (gnuplot's df_readbinary translation)
                     block
                        real(R8P) :: a(2)  !< Corner from the reference, in the image's plane.
                        real(R8P) :: o3(3) !< The reference's place.
                        real(R8P) :: x3(3) !< The corner.
                        real(R8P) :: c3(3) !< The pixel centre.
                        integer(I4P) :: e  !< Coordinate.

                        if (centre_set) then
                           o3 = [centre, lift]
                        elseif (origin_set) then
                           o3 = [origin, lift]
                        else
                           o3 = [cnat + origin, 0.0_R8P]
                        endif
                        a = p - o3(1:2) + SIGNS(1, corner) * half(:, 1) + SIGNS(2, corner) * half(:, 2)
                        x3 = matmul(pmat, [a(1), a(2), 0.0_R8P]) + o3
                        ! then the pixel centre, which the autoscaling sees (gnuplot's image points)
                        a = p - o3(1:2)
                        c3 = matmul(pmat, [a(1), a(2), 0.0_R8P]) + o3
                        do e = 1_I4P, 6_I4P
                           if (e <= 3_I4P) then
                              write(cell, '(ES24.16E3)') x3(e)
                           else
                              write(cell, '(ES24.16E3)') c3(e - 3_I4P)
                           endif
                           w = len_trim(adjustl(cell), kind=I4P)
                           if (e < 6_I4P) then
                              buffer(at + 1:at + w + 1) = trim(adjustl(cell))//' '
                           else
                              buffer(at + 1:at + w + 1) = trim(adjustl(cell))//new_line('a')
                           endif
                           at = at + w + 1_I4P
                        enddo
                     endblock
                     cycle
                  endif
                  if (polygons) then
                     write(cell, '(ES24.16E3)') p(1) + SIGNS(1, corner) * half(1, 1) + SIGNS(2, corner) * half(1, 2)
                  else
                     write(cell, '(ES24.16E3)') p(1)
                  endif
                  w = len_trim(adjustl(cell), kind=I4P)
                  buffer(at + 1:at + w + 1) = trim(adjustl(cell))//' '
                  at = at + w + 1_I4P
                  if (polygons) then
                     write(cell, '(ES24.16E3)') p(2) + SIGNS(1, corner) * half(2, 1) + SIGNS(2, corner) * half(2, 2)
                  else
                     write(cell, '(ES24.16E3)') p(2)
                  endif
                  w = len_trim(adjustl(cell), kind=I4P)
                  buffer(at + 1:at + w + 1) = trim(adjustl(cell))//new_line('a')
                  at = at + w + 1_I4P
               enddo
               ! a polygon per pixel: a blank line after it
               if (polygons) then
                  buffer(at + 1:at + 1) = new_line('a')
                  at = at + 1_I4P
               endif
            enddo
         enddo
         lines = buffer(1:at)
      endblock
      deallocate(bytes)
      ! the datablock, named for this item
      self%binary_count = self%binary_count + 1_I4P
      name = '$__binary'//int_str(int(self%binary_count, I8P))
      call self%symbols%set_string(name, lines)
      items(size(items))%kind = TOKEN_WORD
      items(size(items))%text = name
      ! rotated off the right angles: each pixel a polygon colored by its value (palette) or its packed RGB
      if (polygons) then
         block
            character(len=:), allocatable :: spec   !< The item's using.
            character(len=512), allocatable :: parts(:) !< Its fields as expressions.
            character(len=:), allocatable :: color  !< Color expression.
            logical                       :: rgb    !< rgbimage or rgbalpha.

            spec = ''
            do q = k, last
               if (q > k) then
                  if (tokens(q - 1_I4P)%kind == TOKEN_WORD .and. keyword(tokens(q - 1_I4P)%text, 'using', 1_I4P)) &
                     spec = tokens(q)%text
               endif
            enddo
            if (len(spec) == 0) then
               spec = '1'
               do f = 2_I4P, nfields
                  spec = spec//':'//int_str(int(f, I8P))
               enddo
            endif
            parts = binary_using_parts(spec)
            rgb = style == 'rgbimage' .or. style == 'rgbalpha'
            if (rgb) then
               if (size(parts) < 3) then
                  call fail('plot: '//style//' needs r:g:b fields', iostat, iomsg)
                  return
               endif
               color = '(int('//trim(parts(1))//')*65536+int('//trim(parts(2))//')*256+int('//trim(parts(3))//'))'
            elseif (solid3d) then
               ! the palette's packed color of the value (the set cbrange)
               color = '(palette('//trim(parts(1))//'))'
            else
               color = trim(parts(1))
            endif
            t%kind = TOKEN_WORD
            t%quote = ' '
            ! at the source of the last binary option: the automatic title the item as written (gnuplot's)
            t%first = tokens(k - 1_I4P)%first
            t%last = tokens(k - 1_I4P)%last
            if (.not. has_using) then
               t%text = 'using'
               call push(items, t)
               t%text = int_str(int(nfields + 1_I4P, I8P))//':'//int_str(int(nfields + 2_I4P, I8P))//':'//color
               if (solid3d) t%text = int_str(int(nfields + 1_I4P, I8P))//':'//int_str(int(nfields + 2_I4P, I8P))// &
                                     ':'//int_str(int(nfields + 3_I4P, I8P))//':'//color
               call push(items, t)
            endif
            t%first = tokens(last)%first
            t%last = tokens(last)%last
            q = k
            do while (q <= last)
               if (q > k) then
                  if (tokens(q - 1_I4P)%kind == TOKEN_WORD .and. keyword(tokens(q - 1_I4P)%text, 'using', 1_I4P)) then
                     call push(items, tokens(q))
                     items(size(items))%text = int_str(int(nfields + 1_I4P, I8P))//':'// &
                                               int_str(int(nfields + 2_I4P, I8P))//':'//color
                     if (solid3d) items(size(items))%text = int_str(int(nfields + 1_I4P, I8P))//':'// &
                                                            int_str(int(nfields + 2_I4P, I8P))//':'// &
                                                            int_str(int(nfields + 3_I4P, I8P))//':'//color
                     q = q + 1_I4P
                     cycle
                  endif
               endif
               if (tokens(q)%kind == TOKEN_WORD .and. keyword(tokens(q)%text, 'with', 1_I4P) .and. q < last) then
                  t%text = 'with'
                  call push(items, t)
                  t%text = 'polygons'
                  call push(items, t)
                  q = q + 2_I4P
                  ! gnuplot's pixels (drawn so anyway) dropped
                  if (q <= last) then
                     if (tokens(q)%kind == TOKEN_WORD .and. tokens(q)%text == 'pixels') q = q + 1_I4P
                  endif
                  cycle
               endif
               call push(items, tokens(q))
               q = q + 1_I4P
            enddo
            t%text = 'fs'
            call push(items, t)
            t%text = 'solid'
            call push(items, t)
            t%text = 'noborder'
            call push(items, t)
            t%text = 'lc'
            call push(items, t)
            if (rgb .or. solid3d) then
               t%text = 'rgb'
               call push(items, t)
               t%text = 'variable'
               call push(items, t)
               if (solid3d) then
                  ! the polygons out of the autoscaling, the pixel centres in it (gnuplot autoscales an image by its
                  ! points): `, $__binaryN using CX:CY:CZ every ::0::0 with points ps 0 notitle`
                  t%text = 'noautoscale'
                  call push(items, t)
                  t%kind = TOKEN_COMMA
                  t%text = ','
                  call push(items, t)
                  t%kind = TOKEN_WORD
                  do q = 1_I4P, 11_I4P
                     select case (q)
                     case (1_I4P)
                        t%text = name
                     case (2_I4P)
                        t%text = 'using'
                     case (3_I4P)
                        t%text = int_str(int(nfields + 4_I4P, I8P))//':'//int_str(int(nfields + 5_I4P, I8P))//':'// &
                                 int_str(int(nfields + 6_I4P, I8P))
                     case (4_I4P)
                        t%text = 'every'
                     case (5_I4P)
                        t%text = '::0::0'
                     case (6_I4P)
                        t%text = 'with'
                     case (7_I4P)
                        t%text = 'points'
                     case (8_I4P)
                        t%text = 'ps'
                     case (9_I4P)
                        t%text = '0'
                     case (10_I4P)
                        t%text = 'notitle'
                     case (11_I4P)
                        t%text = '__uncounted'
                     endselect
                     call push(items, t)
                  enddo
               endif
            else
               t%text = 'palette'
               call push(items, t)
               t%text = 'z'
               call push(items, t)
            endif
         endblock
         k = last + 1_I4P
         cycle
      endif
      ! the item's using after the x:y columns of the pixels, or every field; at the source of the last binary
      ! option (the automatic title the item as written)
      t%kind = TOKEN_WORD
      t%quote = ' '
      t%first = tokens(k - 1_I4P)%first
      t%last = tokens(k - 1_I4P)%last
      if (.not. has_using) then
         t%text = 'using'
         call push(items, t)
         t%text = int_str(int(nfields + 1_I4P, I8P))//':'//int_str(int(nfields + 2_I4P, I8P))
         if (three_d) t%text = t%text//':(0)'
         ! a 2D plot of a one-dimensional array: x generated, the fields after it (gnuplot's)
         if (one_dim .and. .not. three_d) t%text = int_str(int(nfields + 1_I4P, I8P))
         ! an image style reads the fields it needs (rgbimage 3, rgbalpha 4, image 1), every field else
         select case (style)
         case ('rgbimage')
            q = min(nfields, 3_I4P)
         case ('rgbalpha')
            q = min(nfields, 4_I4P)
         case ('image')
            q = 1_I4P
         case default
            q = nfields
         endselect
         do f = 1_I4P, q
            t%text = t%text//':'//int_str(int(f, I8P))
         enddo
         call push(items, t)
      endif
      do q = k, last
         if (every_at > 0_I4P .and. (q == every_at .or. q == every_at + 1_I4P)) cycle
         call push(items, tokens(q))
         if (q > k) then
            if (tokens(q - 1_I4P)%kind == TOKEN_WORD .and. keyword(tokens(q - 1_I4P)%text, 'using', 1_I4P)) &
               items(size(items))%text = int_str(int(nfields + 1_I4P, I8P))//':'// &
                                         int_str(int(nfields + 2_I4P, I8P))//trim(merge(':(0)', '    ', three_d))// &
                                         ':'//tokens(q)%text
            if (tokens(q - 1_I4P)%kind == TOKEN_WORD .and. keyword(tokens(q - 1_I4P)%text, 'using', 1_I4P) .and. &
                one_dim .and. .not. three_d) items(size(items))%text = int_str(int(nfields + 1_I4P, I8P))//':'// &
                                                                       tokens(q)%text
         endif
      enddo
      k = last + 1_I4P
   enddo
   contains
      subroutine record_list(text)
      !< The record lengths of `record=N1:N2:...` into `records`.
      character(len=*), intent(in)  :: text  !< Value.
      character(len=:), allocatable :: list  !< Value with a final colon.
      integer(I4P), allocatable     :: more(:) !< Lengths, one more.
      integer(I4P)                  :: a, b, n !< Field start, end, length.

      list = strip_parentheses(text)//':'
      a = 1_I4P
      do while (a <= len(list, kind=I4P))
         b = a + index(list(a:), ':', kind=I4P) - 1_I4P
         read(list(a:b - 1), *, iostat=iostat) n
         if (iostat /= 0_I4P .or. n < 1_I4P) then
            call fail('plot: binary record=N1:N2:... expected', iostat, iomsg)
            return
         endif
         allocate(more(size(records) + 1))
         more(1:size(records)) = records
         more(size(more)) = n
         call move_alloc(more, records)
         a = b + 1_I4P
      enddo
      endsubroutine record_list

      function last_of_item(toks, from) result(last_token)
      !< The last token of the item from `from`: before the next comma, or the last one.
      type(token_object), intent(in) :: toks(:)    !< Tokens.
      integer(I4P),       intent(in) :: from       !< First option token after the binary ones.
      integer(I4P)                   :: last_token !< Last token of the item.
      integer(I4P)                   :: q          !< Counter.

      last_token = from - 1_I4P
      do q = from, size(toks, kind=I4P)
         if (toks(q)%kind == TOKEN_COMMA) exit
         last_token = q
      enddo
      endfunction last_of_item

      function item_style(toks, from) result(sname)
      !< The style of the item from `from` (`with X`), blank if none.
      type(token_object), intent(in) :: toks(:) !< Tokens.
      integer(I4P),       intent(in) :: from    !< First option token after the binary ones.
      character(len=:), allocatable  :: sname   !< Style.
      integer(I4P)                   :: q       !< Counter.

      sname = ''
      do q = from, size(toks, kind=I4P) - 1_I4P
         if (toks(q)%kind == TOKEN_COMMA) exit
         if (toks(q)%kind == TOKEN_WORD .and. keyword(toks(q)%text, 'with', 1_I4P)) &
            sname = style_name(toks(q + 1_I4P)%text)
      enddo
      endfunction item_style

      subroutine load_bytes(file)
      !< The bytes of `file` into `bytes`, the position after the `skip` header bytes.
      character(len=*), intent(in) :: file !< File.

      if (allocated(bytes)) deallocate(bytes)
      open(newunit=u, file=file, access='stream', form='unformatted', action='read', status='old', iostat=iostat)
      if (iostat /= 0_I4P) then
         call fail('plot: cannot open "'//file//'"', iostat, iomsg)
         return
      endif
      inquire(unit=u, size=nbytes)
      allocate(character(len=max(nbytes, 0)) :: bytes)
      if (nbytes > 0) read(u, iostat=iostat) bytes
      close(u)
      pos = skip + 1_I4P
      endsubroutine load_bytes

      subroutine datablock_item(toks, from, text, matrix_words)
      !< The item's file replaced by a datablock of `text` (`matrix_words`: read as gnuplot's `nonuniform matrix`), its
      !< tokens from `from` to its end kept; the new words at the source of the last binary option (the automatic title
      !< the item as written, gnuplot's).
      type(token_object), intent(in) :: toks(:)      !< Tokens.
      integer(I4P),       intent(in) :: from         !< First token after the binary options.
      character(len=*),   intent(in) :: text         !< Datablock text.
      logical,            intent(in) :: matrix_words !< A nonuniform matrix.
      integer(I4P)                   :: q            !< Counter.

      self%binary_count = self%binary_count + 1_I4P
      name = '$__binary'//int_str(int(self%binary_count, I8P))
      call self%symbols%set_string(name, text)
      items(size(items))%kind = TOKEN_WORD
      items(size(items))%text = name
      t%kind = TOKEN_WORD
      t%quote = ' '
      t%first = toks(from - 1_I4P)%first
      t%last = toks(from - 1_I4P)%last
      if (matrix_words) then
         t%text = 'nonuniform'
         call push(items, t)
         t%text = 'matrix'
         call push(items, t)
      endif
      do q = from, last_of_item(toks, from)
         call push(items, toks(q))
      enddo
      endsubroutine datablock_item

      subroutine matrix_block(toks, from)
      !< gnuplot's matrix binary (float32 values, little endian unless big): N, the N x of the columns, then rows of
      !< their y and N values, to the end of the file; as a `nonuniform matrix` datablock.
      type(token_object), intent(in) :: toks(:) !< Tokens.
      integer(I4P),       intent(in) :: from    !< First token after the binary options.
      character(len=32)             :: cell    !< A value written.
      character(len=:), allocatable :: buffer  !< Datablock text.
      integer(I4P)                  :: n       !< Columns.
      integer(I4P)                  :: at      !< Characters written.
      integer(I4P)                  :: col     !< Column counter.
      integer(I4P)                  :: row     !< Row counter.

      call load_bytes(items(size(items))%text)
      if (iostat /= 0_I4P) return
      call read_field('float32', v)
      if (iostat /= 0_I4P) return
      n = nint(v, I4P)
      if (n < 1_I4P) then
         call fail('plot: binary matrix: no columns', iostat, iomsg)
         return
      endif
      allocate(character(len=int(len(bytes), I8P) / 4_I8P * 26_I8P + int(n, I8P) * 26_I8P + 64_I8P) :: buffer)
      at = 0_I4P
      write(cell, '(I0)') n
      call put_cell(buffer, at, trim(cell))
      do col = 1_I4P, n
         call read_field('float32', v)
         if (iostat /= 0_I4P) return
         write(cell, '(ES24.16E3)') v
         call put_cell(buffer, at, ' '//trim(adjustl(cell)))
      enddo
      call put_cell(buffer, at, new_line('a'))
      row = 0_I4P
      do while (pos + 4_I4P * (n + 1_I4P) - 1_I4P <= len(bytes, kind=I4P))
         do col = 0_I4P, n
            call read_field('float32', v)
            write(cell, '(ES24.16E3)') v
            if (col > 0_I4P) call put_cell(buffer, at, ' ')
            call put_cell(buffer, at, trim(adjustl(cell)))
         enddo
         call put_cell(buffer, at, new_line('a'))
         row = row + 1_I4P
      enddo
      if (row == 0_I4P) then
         call fail('plot: binary matrix: no rows', iostat, iomsg)
         return
      endif
      call datablock_item(toks, from, buffer(1:at), .true.)
      deallocate(bytes)
      endsubroutine matrix_block

      subroutine records_block(toks, from)
      !< gnuplot's general binary records (no coordinates generated): the fields of the format (`%*type` read and
      !< dropped; a single specifier for every field, as many as the using reads), record after record, to the end of
      !< the file or for the `record=` lengths (a list N1:N2:... read one after the other, one curve, gnuplot's); one
      !< line each, a datablock its `using` reads as columns.
      type(token_object), intent(in) :: toks(:) !< Tokens.
      integer(I4P),       intent(in) :: from    !< First token after the binary options.
      character(len=32)             :: cell    !< A value written.
      character(len=:), allocatable :: buffer  !< Datablock text.
      integer(I4P)                  :: at      !< Characters written.
      integer(I4P)                  :: size1   !< Bytes of a record.
      integer(I4P)                  :: r, g, c2, q2 !< Counters.
      integer(I4P)                  :: lengths(max(1, size(records))) !< Records of each group.
      logical                       :: to_end  !< Records to the end of the file.

      ! the field types and the fields of a record
      nkinds = 0_I4P
      q2 = 1_I4P
      do while (q2 <= len(format, kind=I4P) .and. nkinds < size(kinds, kind=I4P))
         if (format(q2:q2) /= '%') then
            q2 = q2 + 1_I4P
            cycle
         endif
         c2 = q2 + 1_I4P
         do while (c2 <= len(format, kind=I4P))
            if (format(c2:c2) == '%') exit
            c2 = c2 + 1_I4P
         enddo
         nkinds = nkinds + 1_I4P
         kinds(nkinds) = binary_type_name(format(q2 + 1:c2 - 1))
         q2 = c2
      enddo
      if (nkinds == 0_I4P) then
         nkinds = 1_I4P
         kinds(1) = 'float'
      endif
      nfields = count([(kinds(c2)(1:1) /= '*', c2 = 1_I4P, nkinds)])
      if (nkinds == 1_I4P) then
         nfields = 1_I4P
         do q2 = from + 1_I4P, last_of_item(toks, from)
            if (toks(q2 - 1_I4P)%kind == TOKEN_WORD .and. keyword(toks(q2 - 1_I4P)%text, 'using', 1_I4P)) &
               nfields = max(nfields, highest_column(toks(q2)%text))
         enddo
      endif
      size1 = 0_I4P
      do c2 = 1_I4P, nkinds
         size1 = size1 + kind_bytes(trim(kinds(c2)(merge(2, 1, kinds(c2)(1:1) == '*'):)))
      enddo
      if (nkinds == 1_I4P) size1 = size1 * nfields
      if (size1 < 1_I4P) then
         call fail('plot: binary format: unsupported type "%'//trim(kinds(1))//'"', iostat, iomsg)
         return
      endif
      call load_bytes(items(size(items))%text)
      if (iostat /= 0_I4P) return
      to_end = .not. record_set
      lengths = 0_I4P
      if (size(records) > 0) then
         lengths = records
      elseif (record_set) then
         lengths(1) = shape(1) * max(1_I4P, shape(2))
      endif
      ! an origin alone (`origin=(X,Y[,Z])`) the origin of every record
      if (origin_set .and. size(origins, 2) == 0) origins = reshape([origin, lift], [3, 1])
      allocate(character(len=int(len(bytes), I8P) / max(1_I8P, int(size1, I8P)) * &
                             (int(nfields + 3_I4P, I8P) * 26_I8P + 2_I8P) + 64_I8P) :: buffer)
      at = 0_I4P
      do g = 1_I4P, size(lengths, kind=I4P)
         r = 0_I4P
         ! the bytes skipped before this record (the first record's by load_bytes)
         if (g > 1_I4P .and. g <= size(skips, kind=I4P)) pos = pos + skips(g)
         do
            if (to_end) then
               if (pos + size1 - 1_I4P > len(bytes, kind=I4P)) exit
            else
               if (r >= lengths(g)) exit
               if (pos + size1 - 1_I4P > len(bytes, kind=I4P)) then
                  call fail('plot: binary: the file is shorter than its records', iostat, iomsg)
                  return
               endif
            endif
            f = 0_I4P
            do c2 = 1_I4P, merge(nfields, nkinds, nkinds == 1_I4P)
               if (nkinds == 1_I4P) then
                  call read_field(trim(kinds(1)), v)
               elseif (kinds(c2)(1:1) == '*') then
                  call read_field(trim(kinds(c2)(2:)), v)
                  if (iostat /= 0_I4P) return
                  cycle
               else
                  call read_field(trim(kinds(c2)), v)
               endif
               if (iostat /= 0_I4P) return
               write(cell, '(ES24.16E3)') v
               if (f > 0_I4P) call put_cell(buffer, at, ' ')
               call put_cell(buffer, at, trim(adjustl(cell)))
               f = f + 1_I4P
            enddo
            ! the record's origin, three columns after the fields (added to the coordinates by the using)
            if (size(origins, 2) > 0) then
               do c2 = 1_I4P, 3_I4P
                  write(cell, '(ES24.16E3)') origins(c2, min(g, size(origins, 2, kind=I4P)))
                  call put_cell(buffer, at, ' '//trim(adjustl(cell)))
               enddo
            endif
            call put_cell(buffer, at, new_line('a'))
            r = r + 1_I4P
         enddo
      enddo
      if (size(origins, 2) > 0) then
         ! the coordinates of the using moved by the origin columns (gnuplot's translation of each record)
         block
            type(token_object), allocatable :: moved(:) !< The tokens, the using rewritten.
            character(len=512), allocatable :: parts(:) !< Its fields.
            character(len=:), allocatable   :: spec     !< The new spec.
            integer(I4P)                    :: q3, c3, ncoord !< Counters, coordinates.
            logical                         :: found    !< A using found.

            ncoord = merge(3_I4P, 2_I4P, three_d)
            moved = toks
            found = .false.
            do q3 = from + 1_I4P, last_of_item(toks, from)
               if (toks(q3 - 1_I4P)%kind == TOKEN_WORD .and. keyword(toks(q3 - 1_I4P)%text, 'using', 1_I4P)) then
                  parts = binary_using_parts(toks(q3)%text)
                  spec = ''
                  do c3 = 1_I4P, size(parts, kind=I4P)
                     if (c3 > 1_I4P) spec = spec//':'
                     if (c3 <= ncoord) then
                        spec = spec//'(('//trim(parts(c3))//')+$'//int_str(int(nfields + c3, I8P))//')'
                     else
                        spec = spec//trim(parts(c3))
                     endif
                  enddo
                  moved(q3)%text = spec
                  found = .true.
               endif
            enddo
            if (.not. found) then
               call fail('plot: binary records with origin= need a using', iostat, iomsg)
               return
            endif
            call datablock_item(moved, from, buffer(1:at), .false.)
         endblock
      else
         call datablock_item(toks, from, buffer(1:at), .false.)
      endif
      deallocate(bytes)
      endsubroutine records_block

      subroutine edf_header(file)
      !< gnuplot's EDF reader (breaders.c): the header, blocks of 512 bytes up to one ending in "}\n", gives the array
      !< (Dim_1, Dim_2), the type (DataType), the byte order (ByteOrder), the pixel sizes (PSize_1, PSize_2), the
      !< origin or centre (Origin_1/2, Center_1/2, the centre preferred), the raster axes (RasterAxes: XrightYdown by
      !< default, rows downward); the data after the header.
      character(len=*), intent(in)  :: file   !< EDF file.
      character(len=:), allocatable :: header !< Header.
      character(len=512)            :: block  !< One header block.
      character(len=:), allocatable :: v2     !< A value.
      integer(I4P)                  :: u2, n2 !< Unit, blocks read.

      open(newunit=u2, file=file, access='stream', form='unformatted', action='read', status='old', iostat=iostat)
      if (iostat /= 0_I4P) then
         call fail('plot: cannot open "'//file//'"', iostat, iomsg)
         return
      endif
      header = ''
      n2 = 0_I4P
      do
         read(u2, iostat=iostat) block
         if (iostat /= 0_I4P) then
            close(u2)
            call fail('plot: damaged EDF header of "'//file//'": not a multiple of 512 bytes', iostat, iomsg)
            return
         endif
         n2 = n2 + 1_I4P
         header = header//block
         if (block(511:512) == '}'//new_line('a')) exit
         if (n2 > 64_I4P) then
            close(u2)
            call fail('plot: damaged EDF header of "'//file//'": no end', iostat, iomsg)
            return
         endif
      enddo
      close(u2)
      skip = len(header, kind=I4P)
      array_set = .true.
      one_dim = .false.
      shape = 1_I4P
      if (edf_value(header, 'Dim_1', v2)) read(v2, *, iostat=iostat) shape(1)
      if (edf_value(header, 'Dim_2', v2)) read(v2, *, iostat=iostat) shape(2)
      format = '%float'
      if (edf_value(header, 'DataType', v2)) then
         select case (v2)
         case ('SignedByte')
            format = '%int8'
         case ('UnsignedByte')
            format = '%uint8'
         case ('SignedShort')
            format = '%int16'
         case ('UnsignedShort')
            format = '%uint16'
         case ('SignedInteger', 'SignedLong')
            format = '%int32'
         case ('UnsignedInteger', 'UnsignedLong')
            format = '%uint32'
         case ('Signed64')
            format = '%int64'
         case ('Unsigned64')
            format = '%uint64'
         case ('DoubleValue')
            format = '%float64'
         case default
            format = '%float32'
         endselect
      endif
      big = .false.
      if (edf_value(header, 'ByteOrder', v2)) big = v2 == 'HighByteFirst'
      if (edf_value(header, 'PSize_1', v2)) read(v2, *, iostat=iostat) step(1)
      if (edf_value(header, 'PSize_2', v2)) then
         read(v2, *, iostat=iostat) step(2)
         dy_set = .true.
      endif
      if (edf_value(header, 'Origin_1', v2)) then
         read(v2, *, iostat=iostat) origin(1)
         origin_set = .true.
      endif
      if (edf_value(header, 'Origin_2', v2)) then
         read(v2, *, iostat=iostat) origin(2)
         origin_set = .true.
      endif
      if (edf_value(header, 'Center_1', v2)) then
         read(v2, *, iostat=iostat) centre(1)
         centre_set = .true.
      endif
      if (edf_value(header, 'Center_2', v2)) then
         read(v2, *, iostat=iostat) centre(2)
         centre_set = .true.
      endif
      ! rows downward unless XrightYup
      flip(2) = .true.
      if (edf_value(header, 'RasterAxes', v2)) flip(2) = v2 /= 'XrightYup'
      iostat = 0_I4P
      endsubroutine edf_header

      function edf_value(header, key, val) result(found)
      !< The value of `key = value ;` in the EDF `header`.
      character(len=*),              intent(in)  :: header !< Header.
      character(len=*),              intent(in)  :: key    !< Key.
      character(len=:), allocatable, intent(out) :: val    !< Value.
      logical                                    :: found  !< Found.
      integer(I4P)                               :: a2, b2 !< Positions.

      val = ''
      found = .false.
      a2 = index(header, new_line('a')//key//' ')
      if (a2 == 0_I4P) a2 = index(header, new_line('a')//key//'=')
      if (a2 == 0_I4P) return
      a2 = a2 + 1_I4P + len(key, kind=I4P)
      b2 = index(header(a2:), '=')
      if (b2 == 0_I4P) return
      a2 = a2 + b2
      b2 = index(header(a2:), ';')
      if (b2 == 0_I4P) return
      val = trim(adjustl(header(a2:a2 + b2 - 2_I4P)))
      found = len(val) > 0
      endfunction edf_value

      pure function keep(n, increment, first, last_index) result(kept)
      !< Whether index `n` (from 0) is kept by an every clause: from `first` to `last_index` (-1 the end) by `increment`.
      integer(I4P), intent(in) :: n          !< Index.
      integer(I4P), intent(in) :: increment  !< Increment.
      integer(I4P), intent(in) :: first      !< First index.
      integer(I4P), intent(in) :: last_index !< Last index, -1 for the end.
      logical                  :: kept       !< Kept.

      kept = n >= first
      if (kept .and. last_index >= 0_I4P) kept = n <= last_index
      if (kept .and. increment > 1_I4P) kept = mod(n - first, increment) == 0_I4P
      endfunction keep

      subroutine origin_list(text)
      !< The origins of `origin=(X1,Y1[,Z1]):(X2,Y2[,Z2]):...` into `origins` (z 0 when not given).
      character(len=*), intent(in)  :: text  !< Value.
      integer(I4P)                  :: a, b  !< An origin's parentheses.
      real(R8P)                     :: o(3)  !< One origin.
      character(len=:), allocatable :: inner !< Inside them.

      a = index(text, '(')
      do while (a > 0)
         b = a + index(text(a:), ')') - 1_I4P
         if (b <= a) then
            call fail('plot: binary origin=(X,Y):(X,Y):... expected', iostat, iomsg)
            return
         endif
         inner = text(a + 1_I4P:b - 1_I4P)
         o = 0.0_R8P
         if (count([(inner(q:q) == ',', q = 1_I4P, len(inner, kind=I4P))]) >= 2) then
            read(inner, *, iostat=iostat) o
         else
            read(inner, *, iostat=iostat) o(1:2)
         endif
         if (iostat /= 0_I4P) then
            call fail('plot: binary origin=(X,Y):(X,Y):... expected', iostat, iomsg)
            return
         endif
         origins = reshape([reshape(origins, [size(origins)]), o], [3, size(origins, 2) + 1])
         if (index(text(b:), '(') == 0) exit
         a = b + index(text(b:), '(') - 1_I4P
      enddo
      endsubroutine origin_list

      pure function kind_bytes(kind) result(n)
      !< The bytes of a field of type `kind` (gnuplot's names), 0 if unknown.
      character(len=*), intent(in) :: kind !< Type.
      integer(I4P)                 :: n    !< Bytes.

      select case (kind)
      case ('char', 'uchar', 'int8', 'uint8')
         n = 1_I4P
      case ('short', 'ushort', 'int16', 'uint16')
         n = 2_I4P
      case ('int', 'uint', 'int32', 'uint32', 'float', 'float32')
         n = 4_I4P
      case ('long', 'ulong', 'int64', 'uint64', 'double', 'float64')
         n = 8_I4P
      case default
         n = 0_I4P
      endselect
      endfunction kind_bytes

      pure subroutine put_cell(buffer, at, piece)
      !< `piece` written at the end of `buffer` (`at` characters so far).
      character(len=*), intent(inout) :: buffer !< Text.
      integer(I4P),     intent(inout) :: at     !< Characters written.
      character(len=*), intent(in)    :: piece  !< Text appended.

      buffer(at + 1:at + len(piece)) = piece
      at = at + len(piece, kind=I4P)
      endsubroutine put_cell

      pure function strip_parentheses(text) result(inner)
      !< `text` without its surrounding parentheses.
      character(len=*), intent(in)  :: text  !< Text.
      character(len=:), allocatable :: inner !< Inside.

      inner = trim(adjustl(text))
      if (len(inner) > 0) then
         if (inner(1:1) == '(') inner = inner(2:)
      endif
      if (index(inner, ')') > 0) inner = inner(1:index(inner, ')') - 1)
      endfunction strip_parentheses

      pure function highest_column(spec) result(n)
      !< The highest column a using `spec` reads: its plain column numbers and its `$N`.
      character(len=*), intent(in) :: spec !< Specification.
      integer(I4P)                 :: n    !< Highest column, 0 if none.
      integer(I4P)                 :: a, b, d, v !< Counters, depth, value.
      logical                      :: plain !< A field of digits alone.

      n = 0_I4P
      a = 1_I4P
      d = 0_I4P
      do while (a <= len(spec, kind=I4P))
         if (spec(a:a) == '$') then
            b = a + 1_I4P
            do while (b <= len(spec, kind=I4P))
               if (verify(spec(b:b), '0123456789') /= 0) exit
               b = b + 1_I4P
            enddo
            if (b > a + 1_I4P .and. b - a <= 9) then
               read(spec(a + 1:b - 1), *) v
               n = max(n, v)
            endif
            a = b
            cycle
         endif
         ! a plain field: digits between colons (or the ends), outside parentheses
         if (spec(a:a) == '(') d = d + 1_I4P
         if (spec(a:a) == ')') d = d - 1_I4P
         plain = .false.
         if (d == 0_I4P .and. verify(spec(a:a), '0123456789') == 0) then
            if (a == 1_I4P) then
               plain = .true.
            elseif (spec(a - 1:a - 1) == ':') then
               plain = .true.
            endif
         endif
         if (plain) then
            b = a
            do while (b <= len(spec, kind=I4P))
               if (verify(spec(b:b), '0123456789') /= 0) exit
               b = b + 1_I4P
            enddo
            if (b > len(spec)) then
               if (b - a <= 9) read(spec(a:b - 1), *) v
               if (b - a <= 9) n = max(n, v)
            elseif (spec(b:b) == ':') then
               if (b - a <= 9) read(spec(a:b - 1), *) v
               if (b - a <= 9) n = max(n, v)
            endif
            a = b
            cycle
         endif
         a = a + 1_I4P
      enddo
      endfunction highest_column

      pure function binary_using_parts(spec) result(parts)
      !< The fields of a using `spec` as expressions: a column number N as `$N`, a parenthesized one as it is (fixed
      !< length arrays grown by assignment: nvfortran 26.9 breaks deferred-length self-assignments and move_alloc).
      character(len=*), intent(in)    :: spec     !< Specification.
      character(len=512), allocatable :: parts(:) !< Fields.
      character(len=512), allocatable :: more(:)  !< Fields, one more.
      integer(I4P)                    :: a, b, d  !< Field start, end, depth.

      allocate(parts(0))
      a = 1_I4P
      do while (a <= len(spec, kind=I4P))
         d = 0_I4P
         b = a
         do while (b <= len(spec, kind=I4P))
            if (spec(b:b) == '(') d = d + 1_I4P
            if (spec(b:b) == ')') d = d - 1_I4P
            if (spec(b:b) == ':' .and. d == 0_I4P) exit
            b = b + 1_I4P
         enddo
         allocate(more(size(parts) + 1))
         more(1:size(parts)) = parts
         if (verify(spec(a:b - 1), '0123456789') == 0 .and. b > a) then
            more(size(more)) = '$'//spec(a:b - 1)
         else
            more(size(more)) = spec(a:b - 1)
         endif
         parts = more
         deallocate(more)
         a = b + 1_I4P
      enddo
      endfunction binary_using_parts

      subroutine read_field(kind, value)
      !< The next field of type `kind` from the bytes (gnuplot's %char, %uchar, %short, %ushort, %int, %uint, %long,
      !< %ulong, %float, %double and their sized names), little endian unless big.
      character(len=*), intent(in)  :: kind  !< Type.
      real(R8P),        intent(out) :: value !< Value.
      integer(I4P)                  :: n     !< Bytes.
      character(len=8)              :: b     !< The field's bytes, little endian.
      integer(I4P)                  :: q     !< Byte.

      value = 0.0_R8P
      select case (kind)
      case ('char', 'uchar', 'int8', 'uint8')
         n = 1_I4P
      case ('short', 'ushort', 'int16', 'uint16')
         n = 2_I4P
      case ('int', 'uint', 'int32', 'uint32', 'float', 'float32')
         n = 4_I4P
      case ('long', 'ulong', 'int64', 'uint64', 'double', 'float64')
         n = 8_I4P
      case default
         call fail('plot: binary format: unsupported type "%'//kind//'"', iostat, iomsg)
         return
      endselect
      if (pos + n - 1_I4P > len(bytes, kind=I4P)) then
         call fail('plot: binary: the file is shorter than its array', iostat, iomsg)
         return
      endif
      b = repeat(achar(0), 8)
      do q = 1_I4P, n
         if (big) then
            b(q:q) = bytes(pos + n - q:pos + n - q)
         else
            b(q:q) = bytes(pos + q - 1_I4P:pos + q - 1_I4P)
         endif
      enddo
      pos = pos + n
      select case (kind)
      case ('uchar', 'uint8')
         value = real(iachar(b(1:1)), R8P)
      case ('char', 'int8')
         value = real(iachar(b(1:1)), R8P)
         if (value > 127.0_R8P) value = value - 256.0_R8P
      case ('short', 'int16', 'ushort', 'uint16')
         value = real(iachar(b(1:1)), R8P) + 256.0_R8P * real(iachar(b(2:2)), R8P)
         if (value > 32767.0_R8P .and. (kind == 'short' .or. kind == 'int16')) value = value - 65536.0_R8P
      case ('int', 'int32', 'uint', 'uint32')
         value = real(iachar(b(1:1)), R8P) + 256.0_R8P * (real(iachar(b(2:2)), R8P) + 256.0_R8P * &
                 (real(iachar(b(3:3)), R8P) + 256.0_R8P * real(iachar(b(4:4)), R8P)))
         if (value > 2147483647.0_R8P .and. (kind == 'int' .or. kind == 'int32')) value = value - 4294967296.0_R8P
      case ('long', 'int64', 'ulong', 'uint64')
         value = real(transfer(b(1:8), 0_I8P), R8P)
      case ('float', 'float32')
         value = real(transfer(b(1:4), 0.0_R4P), R8P)
      case default
         value = transfer(b(1:8), 0.0_R8P)
      endselect
      endsubroutine read_field
   endsubroutine binary_items


   subroutine sparse_items(self, tokens, items, iostat, iomsg)
   !< The `plot` tokens with each gnuplot sparse matrix (`'file' sparse matrix=(C,R) [origin=(X0,Y0)] [dx=DX]
   !< [dy=DY]`) read into a datablock, as gnuplot's populate_sparse_matrix: a grid of C x R cells at X0 + i DX, Y0 + j DY
   !< (origin 0,0, DX 1, DY = DX), every point of the item's `using` fields (1:2:3 by default) copied into the cell
   !< nearest to its x:y (rounded), the other cells undefined; the item reads `using 1:2:...` of the datablock. Unlike
   !< gnuplot, a point off its cell's centre is drawn at the centre (the image needs a regular grid).
   class(script_state),            intent(inout) :: self      !< Interpreter.
   type(token_object),              intent(in)    :: tokens(:) !< Items tokens.
   type(token_object), allocatable, intent(out)   :: items(:)  !< Tokens, sparse matrices as datablocks.
   integer(I4P),                    intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable,   intent(out)   :: iomsg     !< Error message.
   character(len=:), allocatable                  :: word      !< Option word.
   character(len=:), allocatable                  :: value     !< Option value.
   character(len=:), allocatable                  :: file      !< The item's file or datablock.
   character(len=:), allocatable                  :: spec      !< The item's using.
   character(len=:), allocatable                  :: name      !< Datablock name.
   character(len=:), allocatable                  :: lines     !< Datablock lines.
   type(datafile_object)                          :: data      !< The item's data.
   type(expression_object), allocatable           :: fields(:) !< Its using fields.
   real(R8P), allocatable                         :: values(:,:) !< Its points.
   real(R8P), allocatable                         :: grid(:,:) !< Cells (field, cell).
   integer(I4P)                                   :: shape(2)  !< Columns and rows.
   real(R8P)                                      :: origin(2) !< Origin.
   real(R8P)                                      :: step(2)   !< Steps.
   real(R8P)                                      :: v         !< A number.
   logical                                        :: dy_set    !< dy given.
   integer(I4P)                                   :: k, q, p, i, j, f !< Counters.
   integer(I4P)                                   :: using_at  !< Token of the using spec, 0 if none.
   type(token_object)                             :: t         !< New token.

   iostat = 0_I4P
   iomsg = ''
   allocate(items(0))
   k = 1_I4P
   do while (k <= size(tokens, kind=I4P))
      if (.not. (tokens(k)%kind == TOKEN_WORD .and. tokens(k)%text == 'sparse' .and. size(items) > 0)) then
         call push(items, tokens(k))
         k = k + 1_I4P
         cycle
      endif
      file = items(size(items))%text
      shape = 0_I4P
      origin = 0.0_R8P
      step = 1.0_R8P
      dy_set = .false.
      k = k + 1_I4P
      do while (k <= size(tokens, kind=I4P))
         if (tokens(k)%kind /= TOKEN_WORD) exit
         word = tokens(k)%text
         value = ''
         if (index(word, '=') > 0) then
            value = word(index(word, '=') + 1:)
            word = word(1:index(word, '=') - 1)
         endif
         select case (word)
         case ('matrix')
            value = strip_parentheses(value)
            read(value, *, iostat=iostat) shape
            if (iostat /= 0_I4P .or. any(shape < 1_I4P)) then
               call fail('plot: sparse matrix=(<cols>,<rows>) [dx=<dx> dy=<dy> origin=(<x0>,<y0>)] expected', iostat, &
                         iomsg)
               return
            endif
         case ('origin')
            value = strip_parentheses(value)
            read(value, *, iostat=iostat) origin
            if (iostat /= 0_I4P) then
               call fail('plot: sparse origin=(<x0>,<y0>) expected', iostat, iomsg)
               return
            endif
         case ('dx', 'dy')
            if (.not. to_number(value, v)) then
               call fail('plot: sparse '//word//'=<value> expected', iostat, iomsg)
               return
            endif
            if (.not. v > 0.0_R8P .and. .not. v < 0.0_R8P) then
               call fail('plot: sparse '//word//' must not be 0', iostat, iomsg)
               return
            endif
            step(merge(1, 2, word == 'dx')) = v
            if (word == 'dy') dy_set = .true.
         case default
            exit
         endselect
         k = k + 1_I4P
      enddo
      if (any(shape < 1_I4P)) then
         call fail('plot: sparse matrix=(<cols>,<rows>) [dx=<dx> dy=<dy> origin=(<x0>,<y0>)] expected', iostat, iomsg)
         return
      endif
      if (.not. dy_set) step(2) = step(1)
      ! the item's using, up to the next comma
      spec = '1:2:3'
      using_at = 0_I4P
      do q = k, size(tokens, kind=I4P)
         if (tokens(q)%kind == TOKEN_COMMA) exit
         if (tokens(q)%kind == TOKEN_WORD .and. keyword(tokens(q)%text, 'using', 1_I4P) .and. &
             q < size(tokens, kind=I4P)) then
            using_at = q + 1_I4P
            spec = tokens(q + 1_I4P)%text
         endif
      enddo
      call load_data(self, data, file, iostat, iomsg)
      if (iostat /= 0_I4P) return
      call parse_using(spec, fields, iostat, iomsg, self%figure%panels(self%figure%current)%degrees, self%symbols, host=self)
      if (iostat /= 0_I4P) return
      if (size(fields) < 3) then
         call fail('plot: sparse matrix needs using x:y:value', iostat, iomsg)
         return
      endif
      call data%table(fields, -1_I4P, [1_I4P, 1_I4P, 0_I4P, 0_I4P, -1_I4P, -1_I4P], values, host=self)
      allocate(grid(size(fields), shape(1) * shape(2)))
      grid = ieee_value(1.0_R8P, ieee_quiet_nan)
      do j = 0_I4P, shape(2) - 1_I4P
         do i = 0_I4P, shape(1) - 1_I4P
            grid(1, j * shape(1) + i + 1_I4P) = origin(1) + real(i, R8P) * step(1)
            grid(2, j * shape(1) + i + 1_I4P) = origin(2) + real(j, R8P) * step(2)
         enddo
      enddo
      do p = 1_I4P, size(values, 1, kind=I4P)
         if (.not. (ieee_is_finite(values(p, 1)) .and. ieee_is_finite(values(p, 2)))) cycle
         if (abs((values(p, 1) - origin(1)) / step(1)) > 1.0e9_R8P .or. &
             abs((values(p, 2) - origin(2)) / step(2)) > 1.0e9_R8P) cycle
         i = nint((values(p, 1) - origin(1)) / step(1), I4P)
         j = nint((values(p, 2) - origin(2)) / step(2), I4P)
         if (i < 0_I4P .or. j < 0_I4P .or. i >= shape(1) .or. j >= shape(2)) cycle
         ! the point whole (gnuplot's), at its cell's place: a regular grid for the image
         grid(3:, j * shape(1) + i + 1_I4P) = values(p, 3:)
      enddo
      block
         type(byte_buffer) :: lines_buf !< Grid lines.

         do p = 1_I4P, size(grid, 2, kind=I4P)
            do f = 1_I4P, size(grid, 1, kind=I4P)
               if (ieee_is_finite(grid(f, p))) then
                  call lines_buf%put(exact_real(grid(f, p)))
               else
                  call lines_buf%put('NaN')
               endif
               if (f < size(grid, 1, kind=I4P)) call lines_buf%put(' ')
            enddo
            call lines_buf%put_line('')
         enddo
         lines = lines_buf%to_string()
      endblock
      deallocate(grid)
      self%binary_count = self%binary_count + 1_I4P
      name = '$__sparse'//int_str(int(self%binary_count, I8P))
      call self%symbols%set_string(name, lines)
      items(size(items))%kind = TOKEN_WORD
      items(size(items))%text = name
      ! the item's tokens, its using the datablock's columns
      t%kind = TOKEN_WORD
      word = '1'
      do f = 2_I4P, size(fields, kind=I4P)
         word = word//':'//int_str(int(f, I8P))
      enddo
      if (using_at == 0_I4P) then
         t%text = 'using'
         call push(items, t)
         t%text = word
         call push(items, t)
      endif
      do q = k, size(tokens, kind=I4P)
         if (tokens(q)%kind == TOKEN_COMMA) exit
         if (q == using_at) then
            t = tokens(q)
            t%text = word
            call push(items, t)
         else
            call push(items, tokens(q))
         endif
      enddo
      k = q
   enddo
   contains
      pure function strip_parentheses(text) result(inner)
      !< `text` without its surrounding parentheses.
      character(len=*), intent(in)  :: text  !< Text.
      character(len=:), allocatable :: inner !< Inner text.

      inner = trim(adjustl(text))
      if (len(inner) >= 2) then
         if (inner(1:1) == '(' .and. inner(len(inner):len(inner)) == ')') inner = inner(2:len(inner) - 1)
      endif
      endfunction strip_parentheses
   endsubroutine sparse_items


   subroutine matrix_header_items(self, tokens, items, iostat, iomsg)
   !< The `plot` tokens with each gnuplot `matrix rowheaders|columnheaders` file without its headers, a datablock in the
   !< same separator: the first row (columnheaders, its first cell a corner with rowheaders) names the columns, the
   !< first cell of each row (rowheaders) names the row; the names become x and y tick labels at the column and row
   !< numbers from 0, as gnuplot's: items of their own appended, `$names using 1:2:xtic(3)` (ytic) with points of
   !< size 0, untitled and out of the autoscaling.
   class(script_state),            intent(inout) :: self      !< Interpreter.
   type(token_object),              intent(in)    :: tokens(:) !< Items tokens.
   type(token_object), allocatable, intent(out)   :: items(:)  !< Tokens, the matrices as datablocks.
   integer(I4P),                    intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable,   intent(out)   :: iomsg     !< Error message.
   character(len=:), allocatable                  :: file      !< The item's file or datablock.
   character(len=:), allocatable                  :: content   !< Its lines.
   character(len=:), allocatable                  :: line      !< A line.
   character(len=:), allocatable                  :: lines     !< Datablock lines.
   character(len=256), allocatable                :: cells(:)  !< Cells of a line (fixed length: nvfortran 26.9
                                                               !< breaks deferred-length array self-assignments).
   character(len=:), allocatable                  :: sep       !< Separator written.
   character(len=:), allocatable                  :: name      !< Datablock name.
   logical                                        :: rows_h    !< rowheaders.
   logical                                        :: cols_h    !< columnheaders.
   logical                                        :: found     !< Datablock found.
   logical                                        :: first     !< First data line still to come.
   character(len=256), allocatable                :: columns(:) !< Column names.
   character(len=256), allocatable                :: rownames(:) !< Row names.
   character(len=256), allocatable                :: grown(:)  !< Row names, one more.
   integer(I4P)                                   :: c0        !< First number cell of a row.
   character(len=:), allocatable                  :: labels    !< Datablock of the names.
   type(token_object)                             :: t         !< New token.
   integer(I4P)                                   :: k, q, a, b, c, u !< Counters, unit.
   integer(I4P)                                   :: file_at   !< Token of the file.

   iostat = 0_I4P
   iomsg = ''
   allocate(items(0))
   k = 1_I4P
   do while (k <= size(tokens, kind=I4P))
      if (.not. (tokens(k)%kind == TOKEN_WORD .and. keyword(tokens(k)%text, 'matrix', 3_I4P) .and. size(items) > 0)) then
         call push(items, tokens(k))
         k = k + 1_I4P
         cycle
      endif
      ! the headers words of this item (up to its comma)
      rows_h = .false.
      cols_h = .false.
      do q = k + 1_I4P, size(tokens, kind=I4P)
         if (tokens(q)%kind == TOKEN_COMMA) exit
         if (tokens(q)%kind /= TOKEN_WORD) cycle
         if (tokens(q)%text == 'rowheaders') rows_h = .true.
         if (tokens(q)%text == 'columnheaders') cols_h = .true.
      enddo
      if (.not. (rows_h .or. cols_h)) then
         call push(items, tokens(k))
         k = k + 1_I4P
         cycle
      endif
      file_at = size(items, kind=I4P)
      file = items(file_at)%text
      if (is_datablock(file)) then
         call self%symbols%string_of(file, content, found)
         if (.not. found) then
            call fail('plot: no datablock '//file, iostat, iomsg)
            return
         endif
      else
         block
            integer(I4P) :: bytes !< File size.

            open(newunit=u, file=file, access='stream', form='unformatted', action='read', status='old', iostat=iostat)
            if (iostat /= 0_I4P) then
               call fail('plot: cannot open "'//file//'"', iostat, iomsg)
               return
            endif
            inquire(unit=u, size=bytes)
            allocate(character(len=bytes) :: content)
            read(u) content
            close(u)
         endblock
      endif
      sep = ' '
      if (len(self%separator) > 0) sep = self%separator(1:1)
      lines = ''
      first = .true.
      a = 1_I4P
      allocate(rownames(0), columns(0))
      do while (a <= len(content))
         b = index(content(a:), new_line('a'))
         if (b == 0) then
            b = len(content) + 1
         else
            b = a + b - 1
         endif
         line = content(a:b - 1)
         a = b + 1
         if (len_trim(line) == 0) cycle
         if (line(verify(line, ' '):verify(line, ' ')) == '#') cycle
         cells = split_cells(line, self%separator)
         if (first .and. cols_h) then
            ! the column names (after the corner cell with rowheaders)
            first = .false.
            c = merge(2_I4P, 1_I4P, rows_h)
            if (size(cells) >= c) then
               deallocate(columns)
               allocate(columns(size(cells) - c + 1))
               columns = cells(c:)
            endif
            cycle
         endif
         first = .false.
         c0 = 1_I4P
         if (rows_h) then
            if (size(cells) < 1) cycle
            ! an assignment, not move_alloc: nvfortran 26.9 leaves the target empty here (bug 31)
            allocate(grown(size(rownames) + 1))
            grown(1:size(rownames)) = rownames
            grown(size(grown)) = cells(1)
            rownames = grown
            deallocate(grown)
            c0 = 2_I4P
         endif
         do c = c0, size(cells, kind=I4P)
            lines = lines//trim(cells(c))
            if (c < size(cells, kind=I4P)) lines = lines//sep
         enddo
         lines = lines//new_line('a')
      enddo
      self%binary_count = self%binary_count + 1_I4P
      name = '$__matrix'//int_str(int(self%binary_count, I8P))
      call self%symbols%set_string(name, lines)
      items(file_at)%kind = TOKEN_WORD
      items(file_at)%text = name
      call push(items, tokens(k))
      do q = k + 1_I4P, size(tokens, kind=I4P)
         if (tokens(q)%kind == TOKEN_COMMA) exit
         if (tokens(q)%kind == TOKEN_WORD .and. (tokens(q)%text == 'rowheaders' .or. tokens(q)%text == 'columnheaders')) &
            cycle
         call push(items, tokens(q))
      enddo
      k = q
      ! the names: items of their own, tick labels at the column (x) and row (y) numbers
      if (size(columns) > 0) call label_item(columns, 'xtic')
      if (size(rownames) > 0) call label_item(rownames, 'ytic')
   enddo
   contains
      subroutine label_item(names, axis)
      !< Append `, $__matrixN using 1:2:AXIS(3) with points ps 0 notitle noautoscale`, its rows `i NaN "name"` (xtic)
      !< or `NaN i "name"` (ytic) in the separator in force.
      character(len=*), intent(in) :: names(:) !< Names.
      character(len=*), intent(in) :: axis     !< `xtic` or `ytic`.
      integer(I4P)                 :: i        !< Name counter.
      character(len=:), allocatable :: number  !< Its number.

      ! the source positions of the item's last token (an item's text is sliced by them)
      t = items(size(items))
      t%quote = ' '
      labels = ''
      do i = 1_I4P, size(names, kind=I4P)
         number = int_str(int(i - 1_I4P, I8P))
         if (axis == 'xtic') then
            labels = labels//number//sep//'NaN'//sep//'"'//trim(names(i))//'"'//new_line('a')
         else
            labels = labels//'NaN'//sep//number//sep//'"'//trim(names(i))//'"'//new_line('a')
         endif
      enddo
      self%binary_count = self%binary_count + 1_I4P
      call self%symbols%set_string('$__matrix'//int_str(int(self%binary_count, I8P)), labels)
      t%kind = TOKEN_COMMA
      t%text = ','
      call push(items, t)
      t%kind = TOKEN_WORD
      t%text = '$__matrix'//int_str(int(self%binary_count, I8P))
      call push(items, t)
      t%text = 'using'
      call push(items, t)
      t%text = '1:2:'//axis//'(3)'
      call push(items, t)
      t%text = 'with'
      call push(items, t)
      t%text = 'points'
      call push(items, t)
      t%text = 'ps'
      call push(items, t)
      t%text = '0'
      call push(items, t)
      t%text = 'notitle'
      call push(items, t)
      t%text = 'noautoscale'
      call push(items, t)
      endsubroutine label_item

      pure function split_cells(text, separator) result(parts)
      !< The cells of `text`: blank separated (empty `separator`), else between the separator characters (empty
      !< cells kept), each trimmed.
      character(len=*), intent(in)    :: text      !< Line.
      character(len=*), intent(in)    :: separator !< Separator characters, empty for blanks.
      character(len=256), allocatable :: parts(:)  !< Cells.
      character(len=256), allocatable :: more(:)   !< Cells, one more.
      character(len=:), allocatable   :: piece     !< A cell.
      integer(I4P)                    :: i, j      !< Counters.

      allocate(parts(0))
      i = 1_I4P
      do while (i <= len(text))
         if (len(separator) == 0) then
            if (text(i:i) == ' ' .or. text(i:i) == achar(9)) then
               i = i + 1_I4P
               cycle
            endif
            j = i
            do while (j <= len(text))
               if (text(j:j) == ' ' .or. text(j:j) == achar(9)) exit
               j = j + 1_I4P
            enddo
         else
            j = i
            do while (j <= len(text))
               if (index(separator, text(j:j)) > 0) exit
               j = j + 1_I4P
            enddo
         endif
         piece = trim(adjustl(text(i:j - 1)))
         allocate(more(size(parts) + 1))
         more(1:size(parts)) = parts
         more(size(more)) = piece
         parts = more
         deallocate(more)
         i = j + 1_I4P
         if (len(separator) > 0 .and. j == len(text)) then
            allocate(more(size(parts) + 1))
            more(1:size(parts)) = parts
            more(size(more)) = ''
            parts = more
            deallocate(more)
         endif
      enddo
      endfunction split_cells
   endsubroutine matrix_header_items


   subroutine mesh_items(self, tokens, values_only, items, iostat, iomsg)
   !< The `mesh` items of a command (foresight_mesh_source) as data in memory, `$__mesh1`, ...: each with its default
   !< `using`, style and title where the item gives none (`values_only`, for `stats`: its values alone). The variables
   !< MESH_time and MESH_iteration are those of the last one, MESH_min and MESH_max the extent of the last slice or line
   !< (contours have levels); the files are watched.
   class(script_state),            intent(inout) :: self        !< Interpreter.
   type(token_object),              intent(in)    :: tokens(:)   !< Tokens.
   logical,                         intent(in)    :: values_only !< The column of the values by default.
   type(token_object), allocatable, intent(out)   :: items(:)    !< Tokens, the meshes as data.
   integer(I4P),                    intent(out)   :: iostat      !< 0 on success.
   character(len=:), allocatable,   intent(out)   :: iomsg       !< Error message.
   type(mesh_item), allocatable                   :: sources(:)  !< The items' data.
   type(token_object)                             :: t           !< A token.
   character(len=:), allocatable                  :: word        !< A word.
   logical                                        :: has_using, has_with, has_title !< Options of the item.
   logical                                        :: found       !< A string variable.
   real(R8P)                                      :: low, high   !< Extent of the values.
   integer(I4P)                                   :: column      !< Column of the values.
   integer(I4P)                                   :: n           !< Meshes.
   type(saved_variable), allocatable              :: loops(:)    !< Loop variables of the item as they were.
   type(token_object), allocatable                :: values(:)   !< The value of a loop variable.
   character(len=:), allocatable                  :: name        !< A loop variable.
   logical                                        :: words       !< Its value is a string.
   integer(I4P)                                   :: r           !< Run whose newest checkpoint is shown, 0 for none.
   integer(I4P)                                   :: k, j, f     !< Counters.

   iostat = 0_I4P
   iomsg = ''
   n = 0_I4P
   do k = 2_I4P, size(tokens, kind=I4P)
      if (is_mesh(tokens, k)) n = n + 1_I4P
   enddo
   allocate(sources(n), items(0))
   n = 0_I4P
   k = 1_I4P
   do while (k <= size(tokens, kind=I4P))
      found = .false.
      if (k < size(tokens, kind=I4P)) found = is_mesh(tokens, k + 1_I4P)
      if (.not. found) then
         call push(items, tokens(k))
         k = k + 1_I4P
         cycle
      endif
      n = n + 1_I4P
      word = tokens(k)%text
      if (tokens(k)%kind /= TOKEN_STRING) then
         call self%symbols%string_of(tokens(k)%text, word, found)
         if (.not. found) then
            call fail('mesh: a file is expected, not '//tokens(k)%text, iostat, iomsg)
            return
         endif
      endif
      sources(n)%file = word
      if (n > 1_I4P .and. len_trim(word) == 0) then
         ! an empty name: the file of the item before, its ghosts and null axes unless given again
         sources(n)%file = sources(n - 1_I4P)%file
         sources(n)%ghosts = sources(n - 1_I4P)%ghosts
         sources(n)%has_ghosts = sources(n - 1_I4P)%has_ghosts
         sources(n)%null_axis = sources(n - 1_I4P)%null_axis
         sources(n)%has_null = sources(n - 1_I4P)%has_null
      endif
      ! the iterations it is in, each of one value (unroll_item): their variables while the options are read
      j = 0_I4P
      do while (k - 2_I4P * (j + 1_I4P) >= 1_I4P)
         if (.not. is_for(tokens, k - 2_I4P * (j + 1_I4P))) exit
         j = j + 1_I4P
      enddo
      if (allocated(loops)) deallocate(loops)
      allocate(loops(j))
      do f = 1_I4P, size(loops, kind=I4P)
         call for_values(self, tokens(k - 2_I4P * (size(loops, kind=I4P) - f + 1_I4P) + 1_I4P)%text, name, values, words, &
                              iostat, iomsg)
         if (iostat /= 0_I4P) return
         call self%symbols%save_variable(name, loops(f))
         call set_loop_variable(self, name, values(1)%text, words)
      enddo
      t = tokens(k)
      k = k + 1_I4P
      call sources(n)%parse(tokens, k, self%symbols, self, iostat, iomsg)
      if (iostat /= 0_I4P) then
         do j = size(loops, kind=I4P), 1_I4P, -1_I4P
            call self%symbols%restore(loops(j))
         enddo
         return
      endif
      r = 0_I4P
      if (.not. sources(n)%has_step) then
         call register_file(self, sources(n)%file)
      elseif (sources(n)%step == STEP_LAST) then
         call register_run(self, sources(n)%file, r)
      endif
      call sources(n)%read(self%symbols, self, self%figure%panels(self%figure%current)%degrees, iostat, iomsg)
      ! the checkpoint is shown, or was found and cannot be: a watch waits for the next one
      if (r > 0_I4P) self%mesh_steps(r) = sources(n)%iteration
      do j = size(loops, kind=I4P), 1_I4P, -1_I4P
         call self%symbols%restore(loops(j))
      enddo
      if (iostat /= 0_I4P) return
      do f = 1_I4P, size(sources(n)%checkpoint%files, kind=I4P)
         call register_file(self, trim(sources(n)%checkpoint%files(f)))
      enddo
      if (sources(n)%one_sided) call mesh_warning(self)
      ! the item: the data, then its options, the missing ones by default
      has_using = .false.
      has_with = .false.
      has_title = .false.
      do j = k, size(tokens, kind=I4P)
         if (tokens(j)%kind == TOKEN_COMMA) exit
         if (tokens(j)%kind /= TOKEN_WORD) cycle
         has_using = has_using .or. keyword(tokens(j)%text, 'using', 1_I4P)
         has_with = has_with .or. keyword(tokens(j)%text, 'with', 1_I4P)
         has_title = has_title .or. keyword(tokens(j)%text, 'title', 1_I4P) .or. keyword(tokens(j)%text, 'notitle', 3_I4P)
      enddo
      t%kind = TOKEN_WORD
      t%quote = ' '
      t%text = MESH_DATA//int_str(int(n, I8P))
      call push(items, t)
      if (.not. has_using) then
         t%text = 'using'
         call push(items, t)
         t%text = sources(n)%default_using()
         if (values_only) t%text = int_str(int(sources(n)%value_column(), I8P))
         call push(items, t)
      endif
      if (.not. has_with .and. .not. values_only) then
         t%text = 'with'
         call push(items, t)
         t%text = sources(n)%default_style()
         call push(items, t)
      endif
      if (.not. has_title .and. .not. values_only) then
         if (sources(n)%default_using() == '4:5') then
            t%text = 'title'
            call push(items, t)
            t%kind = TOKEN_STRING
            t%quote = "'"
            t%text = sources(n)%field
            call push(items, t)
         else
            t%text = 'notitle'
            call push(items, t)
         endif
      endif
      do while (k <= size(tokens, kind=I4P))
         if (tokens(k)%kind == TOKEN_COMMA) exit
         call push(items, tokens(k))
         k = k + 1_I4P
      enddo
      column = sources(n)%value_column()
      low = huge(1.0_R8P)
      high = -huge(1.0_R8P)
      do j = 1_I4P, size(sources(n)%rows, 2, kind=I4P)
         if (.not. ieee_is_finite(sources(n)%rows(column, j))) cycle
         low = min(low, sources(n)%rows(column, j))
         high = max(high, sources(n)%rows(column, j))
      enddo
      if (low > high) then
         low = ieee_value(1.0_R8P, ieee_quiet_nan)
         high = low
      endif
      if (sources(n)%has_values()) then
         call self%symbols%set_value('MESH_min', low, .false.)
         call self%symbols%set_value('MESH_max', high, .false.)
      endif
      call self%symbols%set_value('MESH_time', sources(n)%time, .false.)
      call self%symbols%set_value('MESH_iteration', real(sources(n)%iteration, R8P), .true.)
   enddo
   if (allocated(self%mesh_sources)) deallocate(self%mesh_sources)
   allocate(self%mesh_sources(n))
   do k = 1_I4P, n
      self%mesh_sources(k)%block = sources(k)%block
      call move_alloc(sources(k)%rows, self%mesh_sources(k)%rows)
   enddo
   endsubroutine mesh_items


   subroutine unroll_meshes(self, tokens, items, iostat, iomsg)
   !< The items of a plot, each `mesh` one after `for [...]` written once per value of its iterations (`for [i=1:1]`,
   !< `for [i=2:2]`, ...): its options depend on the variable and are read before the plot's items are.
   class(script_state),            intent(inout) :: self      !< Interpreter.
   type(token_object),              intent(in)    :: tokens(:) !< Tokens.
   type(token_object), allocatable, intent(out)   :: items(:)  !< Tokens, iterations written out.
   integer(I4P),                    intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable,   intent(out)   :: iomsg     !< Error message.
   logical                                        :: looped    !< The item is an iterated mesh.
   integer(I4P)                                   :: first, last !< Tokens of an item.
   integer(I4P)                                   :: k         !< Counter.

   iostat = 0_I4P
   iomsg = ''
   allocate(items(0))
   first = 1_I4P
   do while (first <= size(tokens, kind=I4P))
      last = first
      do while (last < size(tokens, kind=I4P))
         if (tokens(last + 1_I4P)%kind == TOKEN_COMMA) exit
         last = last + 1_I4P
      enddo
      looped = .false.
      do k = first + 1_I4P, last
         if (is_mesh(tokens, k)) looped = is_for(tokens, k - 3_I4P)
      enddo
      if (looped) then
         ! ranges of the axes may come before the first iteration of the first item
         k = first
         do while (.not. is_for(tokens, k))
            call push(items, tokens(k))
            k = k + 1_I4P
         enddo
         call unroll_item(self, tokens(k:last), 1_I4P, items, iostat, iomsg)
         if (iostat /= 0_I4P) return
      else
         if (size(items) > 0) then
            if (items(size(items))%kind /= TOKEN_COMMA) call push_comma(items)
         endif
         do k = first, last
            call push(items, tokens(k))
         enddo
      endif
      first = last + 2_I4P
   enddo
   endsubroutine unroll_meshes


   recursive subroutine unroll_item(self, item, k, items, iostat, iomsg)
   !< Append to `items` the item `item` once per value of its iterations from the token `k` on, those before of one value.
   class(script_state),            intent(inout) :: self      !< Interpreter.
   type(token_object),              intent(in)    :: item(:)   !< Tokens of the item.
   integer(I4P),                    intent(in)    :: k         !< Token after the iterations done.
   type(token_object), allocatable, intent(inout) :: items(:)  !< Tokens.
   integer(I4P),                    intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable,   intent(out)   :: iomsg     !< Error message.
   type(token_object), allocatable                :: values(:) !< Values of an iteration.
   type(token_object), allocatable                :: one(:)    !< The item for one of them.
   type(saved_variable)                           :: saved     !< The variable as it was.
   character(len=:), allocatable                  :: name      !< Variable.
   logical                                        :: words     !< Its values are strings.
   integer(I4P)                                   :: j, m      !< Counters.

   iostat = 0_I4P
   iomsg = ''
   if (.not. is_for(item, k)) then
      if (size(items) > 0) then
         if (items(size(items))%kind /= TOKEN_COMMA .and. items(size(items))%kind /= TOKEN_RANGE) call push_comma(items)
      endif
      do j = 1_I4P, size(item, kind=I4P)
         call push(items, item(j))
      enddo
      return
   endif
   call for_values(self, item(k + 1_I4P)%text, name, values, words, iostat, iomsg)
   if (iostat /= 0_I4P) then
      iomsg = 'for ['//item(k + 1_I4P)%text//']: '//iomsg
      return
   endif
   call self%symbols%save_variable(name, saved)
   do j = 1_I4P, size(values, kind=I4P)
      call set_loop_variable(self, name, values(j)%text, words) ! the next iterations may depend on it
      if (allocated(one)) deallocate(one)
      allocate(one(size(item)))
      do m = 1_I4P, size(item, kind=I4P)
         one(m) = item(m)
      enddo
      if (words) then
         one(k + 1_I4P)%text = name//' in "'//values(j)%text//'"'
      else
         one(k + 1_I4P)%text = name//'='//values(j)%text//':'//values(j)%text
      endif
      call unroll_item(self, one, k + 2_I4P, items, iostat, iomsg)
      if (iostat /= 0_I4P) exit
   enddo
   call self%symbols%restore(saved)
   endsubroutine unroll_item


   pure function binary_item_bytes(item) result(n)
   !< The bytes a binary item's options `item` read: the elements of array=(W[,H]) or record=N1[:N2...] times the bytes
   !< of an element (the format's fields; a single field as many times as the using reads, rgbimage 3, rgbalpha 4).
   character(len=*), intent(in)  :: item  !< Options and the rest of the item.
   integer(I4P)                  :: n     !< Bytes, 0 when unknown.
   character(len=:), allocatable :: v     !< An option's value.
   character(len=:), allocatable :: fmt   !< The format.
   integer(I4P)                  :: count !< Elements.
   integer(I4P)                  :: size1 !< Bytes of an element.
   integer(I4P)                  :: nk    !< Format fields.
   integer(I4P)                  :: nf    !< Fields an element.
   integer(I4P)                  :: q, j !< Counters.

   n = 0_I4P
   count = 0_I4P
   v = option_value('array')
   if (len(v) > 0) then
      count = product_of(v)
   else
      v = option_value('record')
      if (len(v) > 0) count = sum_of(v)
   endif
   if (count < 1_I4P) return
   fmt = option_value('format')
   if (len(fmt) > 1) then
      if (scan(fmt(1:1), '"'//"'") > 0) fmt = fmt(2:len(fmt) - 1)
   endif
   size1 = 0_I4P
   nk = 0_I4P
   q = 1_I4P
   do while (q <= len(fmt, kind=I4P))
      if (fmt(q:q) /= '%') then
         q = q + 1_I4P
         cycle
      endif
      j = q + 1_I4P
      do while (j <= len(fmt, kind=I4P))
         if (fmt(j:j) == '%') exit
         j = j + 1_I4P
      enddo
      nk = nk + 1_I4P
      size1 = size1 + type_bytes(binary_type_name(fmt(q + 1:j - 1)))
      q = j
   enddo
   if (nk == 0_I4P) then
      nk = 1_I4P
      size1 = 4_I4P
   endif
   if (nk == 1_I4P) then
      nf = 1_I4P
      if (index(item, 'rgbimage') > 0) nf = 3_I4P
      if (index(item, 'rgbalpha') > 0) nf = 4_I4P
      v = using_value()
      if (len(v) > 0) nf = max(nf, highest_in(v))
      size1 = size1 * nf
   endif
   n = count * size1
   contains
      pure function option_value(key) result(val)
      !< The value of `key=VALUE` (blanks about `=` allowed), empty if absent.
      character(len=*), intent(in)  :: key !< Option.
      character(len=:), allocatable :: val !< Value.
      integer(I4P)                  :: a, b !< Positions.
      character(len=1)              :: qt  !< Quote.

      val = ''
      a = index(' '//item, ' '//key)
      if (a == 0_I4P) return
      a = a + len(key, kind=I4P)
      do while (a <= len(item, kind=I4P))
         if (item(a:a) /= ' ') exit
         a = a + 1_I4P
      enddo
      if (a > len(item, kind=I4P)) return
      if (item(a:a) /= '=') return
      a = a + 1_I4P
      do while (a <= len(item, kind=I4P))
         if (item(a:a) /= ' ') exit
         a = a + 1_I4P
      enddo
      if (a > len(item, kind=I4P)) return
      b = a
      if (item(a:a) == '"' .or. item(a:a) == "'") then
         qt = item(a:a)
         b = a + index(item(a + 1:), qt)
      elseif (item(a:a) == '(') then
         b = a + index(item(a:), ')') - 1_I4P
      else
         do while (b < len(item, kind=I4P))
            if (item(b + 1:b + 1) == ' ') exit
            b = b + 1_I4P
         enddo
      endif
      if (b < a) b = len(item, kind=I4P)
      val = item(a:b)
      endfunction option_value

      pure function using_value() result(val)
      !< The using spec, empty if none.
      character(len=:), allocatable :: val !< Spec.
      integer(I4P)                  :: a, b !< Positions.

      val = ''
      a = index(' '//item, ' using ')
      if (a == 0_I4P) a = index(' '//item, ' u ')
      if (a == 0_I4P) return
      a = a + index(item(a:), ' ')
      do while (a <= len(item, kind=I4P))
         if (item(a:a) /= ' ') exit
         a = a + 1_I4P
      enddo
      b = a
      do while (b < len(item, kind=I4P))
         if (item(b + 1:b + 1) == ' ') exit
         b = b + 1_I4P
      enddo
      if (a <= len(item, kind=I4P)) val = item(a:b)
      endfunction using_value

      pure function highest_in(spec) result(h)
      !< The highest plain column or $N of a using spec.
      character(len=*), intent(in) :: spec !< Spec.
      integer(I4P)                 :: h    !< Highest column.
      integer(I4P)                 :: a, b, x !< Positions, value.

      h = 0_I4P
      a = 1_I4P
      do while (a <= len(spec, kind=I4P))
         if (verify(spec(a:a), '0123456789') == 0) then
            b = a
            do while (b < len(spec, kind=I4P))
               if (verify(spec(b + 1:b + 1), '0123456789') /= 0) exit
               b = b + 1_I4P
            enddo
            if (b - a < 6) then
               read(spec(a:b), *) x
               if (a == 1_I4P) then
                  h = max(h, x)
               elseif (scan(spec(a - 1:a - 1), ':$') > 0) then
                  h = max(h, x)
               endif
            endif
            a = b + 1_I4P
         else
            a = a + 1_I4P
         endif
      enddo
      endfunction highest_in

      pure function product_of(text) result(p)
      !< The product of the numbers of `(W,H)`, `WxH` or `W`.
      character(len=*), intent(in) :: text !< Value.
      integer(I4P)                 :: p    !< Product.
      character(len=len(text))     :: t    !< Numbers blank separated.
      integer(I4P)                 :: d(3), ios, m !< Dimensions, status, counter.

      t = text
      do m = 1_I4P, len(t, kind=I4P)
         if (scan(t(m:m), '(),x:') > 0) t(m:m) = ' '
      enddo
      d = 1_I4P
      read(t, *, iostat=ios) d
      if (ios /= 0_I4P) then
         d = 1_I4P
         read(t, *, iostat=ios) d(1:2)
         if (ios /= 0_I4P) then
            d = 1_I4P
            read(t, *, iostat=ios) d(1)
         endif
      endif
      p = product(d)
      if (ios /= 0_I4P) p = 0_I4P
      endfunction product_of

      pure function sum_of(text) result(t2)
      !< The sum of the numbers of `N1:N2:...`.
      character(len=*), intent(in) :: text !< Value.
      integer(I4P)                 :: t2   !< Sum.
      integer(I4P)                 :: a, b, x, ios !< Positions, value, status.

      t2 = 0_I4P
      a = 1_I4P
      do while (a <= len(text, kind=I4P))
         b = index(text(a:), ':')
         if (b == 0_I4P) then
            b = len(text, kind=I4P) + 1_I4P
         else
            b = a + b - 1_I4P
         endif
         read(text(a:b - 1), *, iostat=ios) x
         if (ios == 0_I4P) t2 = t2 + x
         a = b + 1_I4P
      enddo
      endfunction sum_of

      pure function type_bytes(kind) result(nb)
      !< Bytes of a field type (gnuplot's names), a skipped one (`*type`) included.
      character(len=*), intent(in) :: kind !< Type.
      integer(I4P)                 :: nb   !< Bytes.
      character(len=:), allocatable :: core !< Without the star.

      core = kind
      if (len(core) > 0) then
         if (core(1:1) == '*') core = core(2:)
      endif
      select case (core)
      case ('char', 'uchar', 'int8', 'uint8')
         nb = 1_I4P
      case ('short', 'ushort', 'int16', 'uint16')
         nb = 2_I4P
      case ('long', 'ulong', 'int64', 'uint64', 'double', 'float64')
         nb = 8_I4P
      case default
         nb = 4_I4P
      endselect
      endfunction type_bytes
   endfunction binary_item_bytes


   pure subroutine regular_grid(x, y, z, xs, ys, grid, problem)
   !< Gather the points (`x`, `y`, `z`) on a regular grid: the sorted distinct finite abscissae `xs` and ordinates `ys`,
   !< evenly spaced, and the values `grid(i, j)` at (`xs(i)`, `ys(j)`), NaN where no point lies; `problem` if the
   !< points do not lie on such a grid.
   real(R8P),                     intent(in)  :: x(:)      !< Abscissae.
   real(R8P),                     intent(in)  :: y(:)      !< Ordinates.
   real(R8P),                     intent(in)  :: z(:)      !< Values.
   real(R8P), allocatable,        intent(out) :: xs(:)     !< Pixel centre abscissae.
   real(R8P), allocatable,        intent(out) :: ys(:)     !< Pixel centre ordinates.
   real(R8P), allocatable,        intent(out) :: grid(:,:) !< Values.
   character(len=:), allocatable, intent(out) :: problem   !< Problem, empty if none.
   logical, allocatable                       :: ok(:)     !< Placeable points.
   integer(I4P)                               :: k         !< Point counter.
   integer(I4P)                               :: i         !< Column.
   integer(I4P)                               :: j         !< Row.

   problem = ''
   ok = ieee_is_finite(x) .and. ieee_is_finite(y)
   xs = distinct(pack(x, ok))
   ys = distinct(pack(y, ok))
   if (size(xs) == 0 .or. size(ys) == 0) then
      problem = 'no points'
      allocate(grid(0, 0))
      return
   endif
   allocate(grid(size(xs), size(ys)))
   grid = ieee_value(1.0_R8P, ieee_quiet_nan)
   do k = 1_I4P, size(x, kind=I4P)
      if (.not. ok(k)) cycle
      i = place(xs, x(k))
      j = place(ys, y(k))
      grid(i, j) = z(k)
   enddo
   if (.not. (even(xs) .and. even(ys))) then
      ! unevenly spaced: a complete grid (as many points as cells, 2 x 2 at least) is still an image, its pixels evenly
      ! spread between the first and last values, as gnuplot places them by the corner points (sampling.dem's
      ! `[v=25:75:4]`: 25, 31, 35, ...)
      if (count(ok) /= size(xs) * size(ys) .or. size(xs) < 2 .or. size(ys) < 2) then
         problem = 'the points are not on a regular grid (evenly spaced x and y)'
         deallocate(grid)
         allocate(grid(0, 0))
         return
      endif
      xs = spread_evenly(xs)
      ys = spread_evenly(ys)
   endif
   contains
      pure function distinct(v) result(d)
      !< Sorted distinct values of `v` (a heap sort: an image has many points).
      real(R8P), intent(in)  :: v(:) !< Values.
      real(R8P), allocatable :: d(:) !< Distinct values, increasing.
      real(R8P), allocatable :: s(:) !< Values being sorted.
      real(R8P)              :: t    !< Value moved.
      integer(I4P)           :: a, b !< Counters.
      integer(I4P)           :: last !< Last element of the heap.
      integer(I4P)           :: n    !< Distinct count.

      allocate(s(size(v)))
      s = v
      last = size(s, kind=I4P)
      a = last / 2_I4P + 1_I4P
      do while (last > 1_I4P)
         if (a > 1_I4P) then
            a = a - 1_I4P
            t = s(a)
         else
            t = s(last)
            s(last) = s(1)
            last = last - 1_I4P
            if (last == 1_I4P) then
               s(1) = t
               exit
            endif
         endif
         n = a
         do
            b = 2_I4P * n
            if (b > last) exit
            if (b < last) then
               if (s(b) < s(b + 1_I4P)) b = b + 1_I4P
            endif
            if (s(b) <= t) exit
            s(n) = s(b)
            n = b
         enddo
         s(n) = t
      enddo
      n = 0_I4P
      do a = 1_I4P, size(s, kind=I4P)
         if (n > 0_I4P) then
            if (s(a) <= s(n)) cycle
         endif
         n = n + 1_I4P
         s(n) = s(a)
      enddo
      allocate(d(n))
      d = s(1:n)
      endfunction distinct

      pure function place(v, p) result(i)
      !< The index of the value `p` in the increasing `v`, which holds it.
      real(R8P), intent(in) :: v(:) !< Values.
      real(R8P), intent(in) :: p    !< Value.
      integer(I4P)          :: i    !< Index.
      integer(I4P)          :: high !< End of the interval.
      integer(I4P)          :: m    !< Middle.

      i = 1_I4P
      high = size(v, kind=I4P) + 1_I4P
      do while (high - i > 1_I4P)
         m = (i + high) / 2_I4P
         if (v(m) <= p) then
            i = m
         else
            high = m
         endif
      enddo
      endfunction place

      pure function even(v) result(yes)
      !< Whether the increasing `v` are evenly spaced.
      real(R8P), intent(in) :: v(:) !< Values.
      logical               :: yes  !< Evenly spaced.
      real(R8P)             :: step !< Mean spacing.
      integer(I4P)          :: a    !< Counter.

      yes = .true.
      if (size(v) < 3) return
      step = (v(size(v)) - v(1)) / real(size(v) - 1, R8P)
      do a = 2_I4P, size(v, kind=I4P)
         if (abs(v(a) - v(a - 1_I4P) - step) > 1.0e-6_R8P * step) yes = .false.
      enddo
      endfunction even

      pure function spread_evenly(v) result(e)
      !< The increasing `v` replaced by as many values evenly spaced from its first to its last.
      real(R8P), intent(in)  :: v(:) !< Values.
      real(R8P), allocatable :: e(:) !< Evenly spaced values.
      integer(I4P)           :: a    !< Counter.

      allocate(e(size(v)))
      if (size(v) < 2) then
         e = v
         return
      endif
      do a = 1_I4P, size(v, kind=I4P)
         e(a) = v(1) + (v(size(v)) - v(1)) * real(a - 1_I4P, R8P) / real(size(v) - 1, R8P)
      enddo
      endfunction spread_evenly
   endsubroutine regular_grid


   pure function binary_type_name(word) result(name)
   !< gnuplot's name of the binary field type `word` (its aliases of `show datafile binary datasizes`: `f` float, `lf`
   !< double, `d` and `i` int, `byte` int8, ...), a leading `*` (a skipped field) kept.
   character(len=*), intent(in)  :: word !< Type as written, without its `%`.
   character(len=:), allocatable :: name !< gnuplot's name.
   character(len=:), allocatable :: core !< Without the `*`.
   character(len=:), allocatable :: star !< The `*` or empty.

   core = trim(adjustl(word))
   star = ''
   if (len(core) > 0) then
      if (core(1:1) == '*') then
         star = '*'
         core = core(2:)
      endif
   endif
   select case (core)
   case ('schar', 'c')
      core = 'char'
   case ('sint', 'i', 'd')
      core = 'int'
   case ('u')
      core = 'uint'
   case ('ld')
      core = 'long'
   case ('lu')
      core = 'ulong'
   case ('f')
      core = 'float'
   case ('lf')
      core = 'double'
   case ('byte')
      core = 'int8'
   case ('ubyte')
      core = 'uint8'
   case ('word')
      core = 'int16'
   case ('uword')
      core = 'uint16'
   endselect
   name = star//core
   endfunction binary_type_name


   subroutine inline_binary(line, text, start, files, iostat, iomsg)
   !< gnuplot's binary inline data: each item `'-' binary OPTIONS` of the plot statement `line` reads its bytes from the
   !< script right after the statement (from `start`, moved past them), as many as its array or records hold (array=
   !< W,H or record=N1:N2... times the bytes of an element: the format's fields, a single field as many times as the
   !< using reads, floats without a format); each item's bytes go to a scratch file (`files`, deleted by the caller)
   !< whose name replaces the `'-'`.
   character(len=:), allocatable,   intent(inout) :: line     !< Statement, rewritten.
   character(len=*),                intent(in)    :: text     !< Script text.
   integer(I4P),                    intent(inout) :: start    !< Position after the statement.
   type(token_object), allocatable, intent(out)   :: files(:) !< Scratch files.
   integer(I4P),                    intent(out)   :: iostat   !< 0 on success.
   character(len=:), allocatable,   intent(out)   :: iomsg    !< Error message.
   type(token_object)                             :: file     !< One file.
   character(len=:), allocatable                  :: item     !< The item's text.
   integer(I4P)                                   :: a, b, n, u, depth, k !< Positions, bytes, unit, depth, counter.
   character(len=1)                               :: quote    !< Open quote.

   iostat = 0_I4P
   iomsg = ''
   allocate(files(0))
   k = 0_I4P
   do
      a = index(line, "'-' binary")
      if (a == 0_I4P) a = index(line, '"-" binary')
      if (a == 0_I4P) exit
      ! the item: up to a comma or a semicolon outside quotes and brackets
      b = a + 10_I4P
      depth = 0_I4P
      quote = ' '
      do while (b <= len(line, kind=I4P))
         if (quote /= ' ') then
            if (line(b:b) == quote) quote = ' '
         elseif (line(b:b) == "'" .or. line(b:b) == '"') then
            quote = line(b:b)
         elseif (scan(line(b:b), '([{') > 0) then
            depth = depth + 1_I4P
         elseif (scan(line(b:b), ')]}') > 0) then
            depth = depth - 1_I4P
         elseif ((line(b:b) == ',' .or. line(b:b) == ';') .and. depth == 0_I4P) then
            exit
         endif
         b = b + 1_I4P
      enddo
      item = line(a + 10_I4P:b - 1_I4P)
      n = binary_item_bytes(item)
      if (n < 1_I4P) then
         call fail("plot: binary inline data ('-'): array= or record= expected", iostat, iomsg)
         return
      endif
      if (start + n - 1_I4P > len(text, kind=I4P)) then
         call fail("plot: binary inline data ('-'): the script ends before its bytes", iostat, iomsg)
         return
      endif
      k = k + 1_I4P
      file%text = '.foresight_inline_'//trim(int_str(int(k, I8P)))//'.bin'
      open(newunit=u, file=file%text, access='stream', form='unformatted', status='replace', iostat=iostat)
      if (iostat /= 0_I4P) then
         call fail('plot: cannot write the scratch file "'//file%text//'"', iostat, iomsg)
         return
      endif
      write(u) text(start:start + n - 1_I4P)
      close(u)
      start = start + n
      files = [files, file]
      line = line(1:a - 1_I4P)//"'"//file%text//"' binary"//line(a + 10_I4P:)
   enddo
   ! the bytes end where a line ends: the rest of that line read as nothing
   if (start <= len(text, kind=I4P)) then
      if (text(start:start) == new_line('a')) start = start + 1_I4P
   endif
   endsubroutine inline_binary

endmodule foresight_script_binary
