!< foresight_script_annotations, label, arrow, object, pixmap, wall and voxel commands.
module foresight_script_annotations
!< foresight_script_annotations, label, arrow, object, pixmap, wall and voxel commands.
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
public :: annotation_option
public :: wall_option
public :: voxel_option
public :: voxel_statement
public :: fill_grid
public :: voxel_items

contains
   subroutine annotation_option(self, tokens, iostat, iomsg)
   !< `set label [N] ["text"] [at POS] [left|center|right] [norotate|rotate [by A]] [front|back] [tc COLOR] [point
   !< [pt N] [ps S] [lc C]|nopoint] [offset X,Y] [font F] [noenhanced]`,
   !< `set arrow [N] [from POS to|rto POS] [as|arrowstyle S] [nohead|head|backhead|heads] [size [SYS] L,A[,B]]
   !< [filled|empty|nofilled|noborder] [front|back] [lc C] [lt N] [lw W] [dt N]` (`as S` the look of `set style arrow
   !< S`, the options after it applied on it), `set style arrow S [default|ARROW OPTIONS]`,
   !< `set object [N] rectangle [from POS to|rto POS|center|at POS size W,H] | circle [at|center POS] size R [arc
   !< [A:B]] | ellipse [at|center POS] size W,H [angle A] | polygon from POS to POS ... [front|back|behind] [clip|noclip]
   !< [fc|fillcolor COLOR] [fs FILL] [lw W] [dt N] [default]` (a new rectangle in the style of `set style rectangle
   !< [fc C] [fs FILL] [lw W] [dt N]`, its layer not taken, as gnuplot 6.0); `set label|arrow|object N ...` without a
   !< position changes tag N (gnuplot's). A position is `[SYS] x, [SYS] y`, SYS among first (default), second, graph,
   !< screen, character, the system of x also y's unless given; each coordinate an expression, or a time string on a
   !< time axis.
   class(script_state),          intent(inout) :: self      !< Interpreter.
   type(token_object),            intent(in)    :: tokens(:) !< Option tokens (the option first).
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   character(len=:), allocatable                :: option    !< `label`, `arrow` or `object`.
   character(len=:), allocatable                :: word      !< Current word.
   character(len=:), allocatable                :: text      !< String.
   type(label_object)                           :: label     !< Label.
   type(arrow_object)                           :: arrow     !< Arrow.
   type(shape_object)                           :: object    !< Object.
   type(pixmap_object)                          :: pix       !< Pixmap.
   type(place_object)                           :: p         !< A position.
   type(line_style_object)                      :: line      !< Line properties read.
   integer(I4P)                                 :: i         !< Token counter.
   integer(I4P)                                 :: tag       !< Tag.
   integer(I4P)                                 :: k         !< Counter.
   logical                                      :: found     !< The tag exists.
   logical                                      :: placed    !< A position given.
   logical                                      :: kind_set  !< An object kind given.
   real(R8P)                                    :: v         !< A number.
   logical                                      :: polar_place !< A position `polar THETA, R`.
   real(R8P)                                    :: palette_read !< The value of a `tc palette cb V|frac F` read.

   iostat = 0_I4P
   iomsg = ''
   if (keyword(tokens(1)%text, 'label', 3_I4P)) then
      option = 'label'
   elseif (keyword(tokens(1)%text, 'arrow', 3_I4P)) then
      option = 'arrow'
   elseif (tokens(1)%text == 'arrowstyle') then
      option = 'style arrow'
   elseif (tokens(1)%text == 'rectanglestyle') then
      option = 'style rectangle'
   elseif (tokens(1)%text == 'pixmap') then
      option = 'pixmap'
   else
      option = 'object'
   endif
   i = 2_I4P
   tag = 0_I4P
   ! a tag: a number (or an expression) before anything else
   if (i <= size(tokens, kind=I4P)) then
      if (tokens(i)%kind == TOKEN_WORD .and. .not. is_annotation_word(tokens(i)%text)) then
         call self%symbols%value_of(tokens(i)%text, v, found)
         ! a numeric constant expression too, `set object i*11 noclip` in a loop (clipobject.dem); never a string one
         ! (`set label sprintf("%s%d", w, k) at ...`, its text)
         if (.not. found .and. scan(tokens(i)%text, '"'//"'") == 0) then
            block
               character(len=:), allocatable :: message !< Not a constant.
               integer(I4P)                  :: status  !< Constant status.

               call self%symbols%constant(tokens(i)%text, v, status, message, host=self)
               found = status == 0_I4P
            endblock
         endif
         if (to_number(tokens(i)%text, v) .or. scan(tokens(i)%text(1:1), '0123456789(') > 0 .or. found) then
            k = i - 1_I4P
            if (.not. next_integer(tokens, k, tag, iostat, iomsg, self%symbols, host=self)) return
            if (tag < 1_I4P) then
               call fail('set '//option//': the tag must be positive', iostat, iomsg)
               return
            endif
            i = k + 1_I4P
         endif
      endif
   endif
   ! an existing tag is modified (gnuplot): start from it
   found = .false.
   associate(panel => self%figure%panels(self%figure%current))
      select case (option)
      case ('label')
         if (allocated(panel%notes) .and. tag > 0_I4P) then
            do k = 1_I4P, size(panel%notes, kind=I4P)
               if (panel%notes(k)%tag == tag) then
                  label = panel%notes(k)
                  found = .true.
               endif
            enddo
         endif
      case ('arrow')
         if (allocated(panel%arrows) .and. tag > 0_I4P) then
            do k = 1_I4P, size(panel%arrows, kind=I4P)
               if (panel%arrows(k)%tag == tag) then
                  arrow = panel%arrows(k)
                  found = .true.
               endif
            enddo
         endif
      case ('style arrow')
         ! a style is redefined from gnuplot's default arrow
         continue
      case ('style rectangle')
         object = self%rectangle_style
         found = .true.
      case ('pixmap')
         if (allocated(panel%pixmaps) .and. tag > 0_I4P) then
            do k = 1_I4P, size(panel%pixmaps, kind=I4P)
               if (panel%pixmaps(k)%tag == tag) then
                  pix = panel%pixmaps(k)
                  found = .true.
               endif
            enddo
         endif
      case default
         if (allocated(panel%objects) .and. tag > 0_I4P) then
            do k = 1_I4P, size(panel%objects, kind=I4P)
               if (panel%objects(k)%tag == tag) then
                  object = panel%objects(k)
                  found = .true.
               endif
            enddo
         endif
      endselect
   endassociate
   if (.not. found) then
      label%text = ''
      label%color = ''
      arrow%color = ''
      arrow%dashes = ''
      object%kind = 'rectangle'
      call default_object(object)
   endif
   if (option == 'style arrow' .and. tag == 0_I4P) then
      call fail('set style arrow: a style number is expected', iostat, iomsg)
      return
   endif
   if (option == 'pixmap' .and. tag == 0_I4P) then
      call fail('set pixmap: a pixmap number is expected', iostat, iomsg)
      return
   endif
   pix%tag = tag
   if (option == 'pixmap' .and. tag == 0_I4P) then
      call fail('set pixmap: a pixmap number is expected', iostat, iomsg)
      return
   endif
   pix%tag = tag
   label%tag = tag
   arrow%tag = tag
   object%tag = tag
   placed = found
   kind_set = found
   ! gnuplot: `set style arrow N` again changes style N, the options not given kept (`default` resets it)
   if (option == 'style arrow' .and. allocated(self%arrow_styles)) then
      block
         integer(I4P) :: j !< Style counter.

         do j = 1_I4P, size(self%arrow_styles, kind=I4P)
            if (self%arrow_styles(j)%tag == tag) arrow = self%arrow_styles(j)
         enddo
      endblock
   endif
   select case (option)
   case ('label')
      call label_words
   case ('arrow', 'style arrow')
      call arrow_words
   case ('pixmap')
      call pixmap_words
   case default
      call object_words
   endselect
   if (iostat /= 0_I4P) return
   select case (option)
   case ('style arrow')
      call store_arrow_style
   case ('style rectangle')
      ! the style words only: no position, the layer not taken (as gnuplot 6.0)
      if (allocated(object%points) .or. trim(object%kind) /= 'rectangle') then
         call fail('set style rectangle: style options only (fc, fs, lw, dt, default)', iostat, iomsg)
         return
      endif
      object%layer = 'back'
      object%tag = 0_I4P
      self%rectangle_style = object
   case ('label')
      call self%figure%add_label(label)
   case ('pixmap')
      if (.not. allocated(pix%png)) then
         call fail('set pixmap: a PNG file is expected', iostat, iomsg)
         return
      endif
      call self%figure%add_pixmap(pix)
   case ('arrow')
      if (.not. placed) then
         call fail('set arrow: from POS to|rto POS expected', iostat, iomsg)
         return
      endif
      call self%figure%add_arrow(arrow)
   case default
      if (.not. allocated(object%points)) then
         ! a polygon without vertices yet: nothing to draw, accepted as gnuplot does
         if (trim(object%kind) == 'polygon') return
         call fail('set object: a rectangle, circle, ellipse or polygon with its position expected', iostat, iomsg)
         return
      endif
      call self%figure%add_object(object)
   endselect
   contains
      subroutine store_arrow_style
      !< Keep `arrow` as the arrow style of its tag (the earlier one changed by the options): its look only.
      integer(I4P) :: j !< Style counter.

      if (option == 'style arrow' .and. placed) then
         call fail('set style arrow: style options only, no position', iostat, iomsg)
         return
      endif
      if (.not. allocated(self%arrow_styles)) allocate(self%arrow_styles(0))
      do j = 1_I4P, size(self%arrow_styles, kind=I4P)
         if (self%arrow_styles(j)%tag == arrow%tag) then
            self%arrow_styles(j) = arrow
            return
         endif
      enddo
      call push(self%arrow_styles, arrow)
      endsubroutine store_arrow_style

      subroutine apply_arrow_style
      !< `as N` or `arrowstyle N` (token `i`): the look of style N, the options after it applied on it.
      integer(I4P)       :: n     !< Style number.
      integer(I4P)       :: j     !< Style counter.
      type(arrow_object) :: style !< The style.

      if (.not. next_integer(tokens, i, n, iostat, iomsg, self%symbols, host=self)) return
      do j = 1_I4P, size(self%arrow_styles, kind=I4P)
         if (self%arrow_styles(j)%tag == n) then
            style = self%arrow_styles(j)
            arrow%head = style%head
            arrow%length = style%length
            arrow%length_system = style%length_system
            arrow%angle = style%angle
            arrow%fill = style%fill
            arrow%front = style%front
            arrow%color = style%color
            arrow%lw = style%lw
            arrow%dashes = style%dashes
            return
         endif
      enddo
      call fail('set arrow: arrow style '//int_str(int(n, I8P))//' is not defined (set style arrow N ...)', iostat, &
                iomsg)
      endsubroutine apply_arrow_style

      subroutine pixmap_words
      !< gnuplot `set pixmap N "file.png" [at POS] [size W,H | width W | height H] [center] [behind|back|front]`: the
      !< PNG file read now (its width and height from its header), POS its lower left corner (its centre with
      !< `center`), W and H in their systems (`first` by default), the other side by the aspect with `width` or
      !< `height` alone, its own pixels without.
      character(len=:), allocatable :: word !< Current word.

         do while (i <= size(tokens, kind=I4P))
            word = tokens(i)%text
            if (tokens(i)%kind == TOKEN_STRING) then
               call read_png(word)
               if (iostat /= 0_I4P) return
            elseif (word == 'at') then
               call position(pix%at)
            elseif (word == 'size') then
               call position(pix%span)
               pix%sized = 1_I4P
            elseif (word == 'width') then
               pix%span%sx = 'first'
               call coordinate(pix%span%x, pix%span%sx)
               pix%sized = 2_I4P
            elseif (word == 'height') then
               pix%span%sy = 'first'
               call coordinate(pix%span%y, pix%span%sy)
               pix%sized = 3_I4P
            elseif (word == 'center' .or. word == 'centre') then
               pix%center = .true.
            elseif (word == 'colormap') then
               ! gnuplot's pixmap_from_colormap: the colormap's entries a column of pixels, the first at the top
               if (i >= size(tokens, kind=I4P)) then
                  call fail('set pixmap: colormap NAME expected', iostat, iomsg)
                  return
               endif
               i = i + 1_I4P
               call colormap_pixels(tokens(i)%text)
            elseif (is_word(word, 'behind back front')) then
               pix%layer = word
            else
               call fail('set pixmap: unsupported option "'//word//'" (a file, colormap, at, size, width, height, '// &
                         'center, behind, back, front are)', iostat, iomsg)
            endif
            if (iostat /= 0_I4P) return
            i = i + 1_I4P
         enddo
      endsubroutine pixmap_words

      subroutine colormap_pixels(name)
      !< The named colormap `name` into `pix`, as gnuplot 6.0's pixmap_from_colormap: one column of its entries
      !< (new_colormap: `maxcolors` of them up to 256, else 256, entry i the palette at gray i/(N-1)), the first on top.
      character(len=*), intent(in) :: name   !< Colormap.
      integer(I4P), allocatable    :: rgba(:,:,:) !< Pixels.
      integer(I4P)                 :: k      !< Colormap index.
      integer(I4P)                 :: n      !< Entries.
      integer(I4P)                 :: r      !< Entry.

      k = colormap_index(self, name)
      if (k == 0_I4P) then
         call fail('set pixmap: no colormap "'//name//'" (set colormap new NAME)', iostat, iomsg)
         return
      endif
      n = 256_I4P
      if (self%colormaps(k)%palette%maxcolors > 0_I4P .and. self%colormaps(k)%palette%maxcolors <= 256_I4P) &
         n = self%colormaps(k)%palette%maxcolors
      allocate(rgba(4, 1, n))
      do r = 1_I4P, n
         rgba(1:3, 1, r) = self%colormaps(k)%palette%rgb(real(r - 1_I4P, R8P) / real(max(1_I4P, n - 1_I4P), R8P))
         rgba(4, 1, r) = 255_I4P
      enddo
      pix%png = png_base64(rgba)
      pix%pixels = [1_I4P, n]
      pix%wide_png = png_base64(reshape(rgba, [4, n, 1]))
      endsubroutine colormap_pixels

      subroutine read_png(file)
      !< The PNG `file` into `pix`: its bytes as base64, its width and height (the IHDR chunk, big endian).
      character(len=*), intent(in)  :: file     !< File name.
      integer(I1P), allocatable     :: bytes(:) !< File bytes.
      character(len=:), allocatable :: code     !< Base64.
      integer(I4P)                  :: unit     !< File unit.
      integer(I4P)                  :: n        !< File size [bytes].
      integer(I4P)                  :: ios      !< I/O status.
      integer(I4P)                  :: k        !< Byte counter.
      integer(I4P), parameter       :: SIGNATURE(8) = [137_I4P, 80_I4P, 78_I4P, 71_I4P, 13_I4P, 10_I4P, 26_I4P, &
                                                       10_I4P] !< PNG signature.

         open(newunit=unit, file=file, access='stream', form='unformatted', action='read', status='old', iostat=ios)
         if (ios /= 0_I4P) then
            call fail('set pixmap: cannot open "'//file//'"', iostat, iomsg)
            return
         endif
         inquire(unit=unit, size=n)
         if (n < 24_I4P) then
            close(unit)
            call fail('set pixmap: "'//file//'" is not a PNG file (foresight reads PNG files only)', iostat, iomsg)
            return
         endif
         allocate(bytes(n))
         read(unit, iostat=ios) bytes
         close(unit)
         if (ios /= 0_I4P) then
            call fail('set pixmap: cannot read "'//file//'"', iostat, iomsg)
            return
         endif
         do k = 1_I4P, 8_I4P
            if (iand(int(bytes(k), I4P), 255_I4P) /= SIGNATURE(k)) then
               call fail('set pixmap: "'//file//'" is not a PNG file (foresight reads PNG files only)', iostat, iomsg)
               return
            endif
         enddo
         pix%pixels = 0_I4P
         do k = 1_I4P, 4_I4P
            pix%pixels(1) = pix%pixels(1) * 256_I4P + iand(int(bytes(16_I4P + k), I4P), 255_I4P)
            pix%pixels(2) = pix%pixels(2) * 256_I4P + iand(int(bytes(20_I4P + k), I4P), 255_I4P)
         enddo
         code = base64_encode(bytes)
         pix%png = code
         if (allocated(pix%wide_png)) deallocate(pix%wide_png)
      endsubroutine read_png

      pure function is_annotation_word(w) result(yes)
      !< Whether `w` is an option word of the annotations (not a tag).
      character(len=*), intent(in) :: w   !< Word.
      logical                      :: yes !< An option word.

      yes = is_word(w, 'at from to rto left center centre right rotate norotate front back behind tc textcolor '// &
                    'point nopoint offset font noenhanced enhanced rect rectangle circle ellipse polygon size arc '// &
                    'angle fc fillcolor fs fillstyle lw linewidth lc linecolor lt linetype dt dashtype nohead head '// &
                    'backhead heads filled empty nofilled noborder clip noclip default units boxed noboxed as arrowstyle '// &
                    'noenh noenha noenhan noenhanc noenhance enh enha enhan enhanc enhance width height '// &
                    'depthorder depth deptho depthor depthord depthorde wedge nowedge')
      endfunction is_annotation_word

      subroutine position(q)
      !< A position `[SYS] x, [SYS] y` from token `i` (left on its last token).
      type(place_object), intent(out) :: q !< Position.

      q = place_object()
      ! gnuplot's `polar THETA, R`: the first-axis x, y of that theta and radius on a polar panel, with the theta
      ! origin, direction and angle unit set now (gnuplot converts when drawing)
      polar_place = .false.
      if (i < size(tokens, kind=I4P)) polar_place = tokens(i + 1_I4P)%text == 'polar'
      if (polar_place) then
         i = i + 1_I4P
         call coordinate(q%x, q%sx)
         if (iostat /= 0_I4P) return
         if (i >= size(tokens, kind=I4P)) then
            call fail('set '//option//': a polar position is "polar theta, r"', iostat, iomsg)
            return
         endif
         i = i + 1_I4P
         call coordinate(q%y, q%sy)
         if (iostat /= 0_I4P) return
         associate(panel => self%figure%panels(self%figure%current))
            block
               real(R8P) :: phi !< Page angle [rad].
               real(R8P) :: rho !< Distance from the pole.

               phi = q%x
               if (panel%degrees) phi = phi * acos(-1.0_R8P) / 180.0_R8P
               if (panel%theta_clockwise) phi = -phi
               phi = phi + panel%theta_origin * acos(-1.0_R8P) / 180.0_R8P
               rho = q%y
               if (panel%raxis%min_fixed) rho = rho - panel%raxis%min_user
               q%x = rho * cos(phi)
               q%y = rho * sin(phi)
               q%sx = 'first'
               q%sy = 'first'
            endblock
         endassociate
         ! a third coordinate: gnuplot's z, of the 3D views
         q%sz = 'first'
         if (i < size(tokens, kind=I4P)) then
            if (tokens(i + 1_I4P)%kind == TOKEN_COMMA) then
               i = i + 1_I4P
               call coordinate(q%z, q%sz)
            endif
         endif
         return
      endif
      call coordinate(q%x, q%sx)
      if (iostat /= 0_I4P) return
      q%sy = q%sx
      if (i >= size(tokens, kind=I4P)) then
         call fail('set '//option//': a position is "x, y"', iostat, iomsg)
         return
      endif
      if (tokens(i + 1_I4P)%kind /= TOKEN_COMMA) then
         call fail('set '//option//': a position is "x, y", found "'//tokens(i + 1_I4P)%text//'"', iostat, iomsg)
         return
      endif
      i = i + 1_I4P
      call coordinate(q%y, q%sy)
      if (iostat /= 0_I4P) return
      ! a third coordinate: gnuplot's z, of the 3D views (its system the y one's unless given)
      q%sz = q%sy
      if (i < size(tokens, kind=I4P)) then
         if (tokens(i + 1_I4P)%kind == TOKEN_COMMA) then
            i = i + 1_I4P
            call coordinate(q%z, q%sz)
         endif
      endif
      endsubroutine position

      subroutine coordinate(value, system)
      !< One coordinate `[SYS] value` after token `i`, `i` left on its value.
      real(R8P),        intent(out)   :: value  !< Value.
      character(len=9), intent(inout) :: system !< Its system (kept if not given).
      character(len=:), allocatable   :: written !< Value as written.

      value = 0.0_R8P
      i = i + 1_I4P
      if (i > size(tokens, kind=I4P)) then
         call fail('set '//option//': a coordinate is missing', iostat, iomsg)
         return
      endif
      if (tokens(i)%kind == TOKEN_WORD .and. coordinate_system(tokens(i)%text) /= '') then
         ! gnuplot's abbreviations: fir$st, sec$ond, gr$aph, sc$reen, char$acter
         system = coordinate_system(tokens(i)%text)
         i = i + 1_I4P
         if (i > size(tokens, kind=I4P)) then
            call fail('set '//option//': a coordinate is missing after '//trim(system), iostat, iomsg)
            return
         endif
      endif
      written = tokens(i)%text
      if (tokens(i)%kind == TOKEN_STRING) then
         written = '"'//written//'"'
      elseif (expression_end(tokens, i) > i) then
         ! an expression written with blanks, `1, 3 + 2`: its tokens
         written = expression_source(tokens(i:expression_end(tokens, i)))
         i = expression_end(tokens, i)
      endif
      call range_value(self, written, value, iostat, iomsg)
      if (iostat /= 0_I4P) iomsg = 'set '//option//': '//iomsg
      endsubroutine coordinate

      subroutine pair_systems(values, systems)
      !< Two coordinates `[SYS] a, [SYS] b` after token `i` (an offset), each with its system, the second in the first's
      !< unless given (gnuplot's get_position_type); `i` left on the last.
      real(R8P),        intent(out)   :: values(2)  !< Numbers.
      character(len=9), intent(inout) :: systems(2) !< Their systems.

      call coordinate(values(1), systems(1))
      if (iostat /= 0_I4P) return
      values(2) = 0.0_R8P
      systems(2) = systems(1)
      if (i < size(tokens, kind=I4P)) then
         if (tokens(i + 1_I4P)%kind == TOKEN_COMMA) then
            i = i + 1_I4P
            call coordinate(values(2), systems(2))
         endif
      endif
      endsubroutine pair_systems

      subroutine label_words
      !< The words of `set label`.
      do while (i <= size(tokens, kind=I4P))
         word = tokens(i)%text
         if (tokens(i)%kind == TOKEN_STRING .or. (tokens(i)%kind == TOKEN_WORD .and. .not. is_annotation_word(word))) &
            then
            if (.not. string_expression(self, tokens, i, text, iostat, iomsg)) then
               iomsg = 'set label: '//iomsg
               return
            endif
            label%text = text
         elseif (word == 'at') then
            call position(label%at)
         elseif (is_word(word, 'left center centre right')) then
            label%justify = word
            if (word == 'centre') label%justify = 'center'
         elseif (word == 'norotate') then
            label%rotate = 0.0_R8P
         elseif (word == 'rotate') then
            label%rotate = 90.0_R8P
            if (i < size(tokens, kind=I4P)) then
               if (tokens(i + 1_I4P)%text == 'by') then
                  i = i + 1_I4P
                  if (.not. next_real(tokens, i, label%rotate, iostat, iomsg, self%symbols, host=self)) return
               endif
            endif
         elseif (word == 'front' .or. word == 'back') then
            label%front = word == 'front'
         elseif (word == 'tc' .or. keyword(word, 'textcolor', 5_I4P)) then
            call color_words(label%color, palette_ok=.true.)
            ! `tc palette z|cb V|frac F`: the color resolved with the color axis, when drawn
            if (allocated(label%color)) then
               if (index(label%color, '*palette') == 1) then
                  label%palette = merge(1_I4P, merge(2_I4P, 3_I4P, label%color == LC_PALETTE_CB), &
                                        label%color == LC_PALETTE_Z)
                  label%palette_value = palette_read
                  label%color = ''
               else
                  label%palette = 0_I4P
               endif
            endif
         elseif (word == 'point') then
            label%point = .true.
            do while (i < size(tokens, kind=I4P))
               if (.not. is_line_option(tokens(i + 1_I4P)%text)) exit
               i = i + 1_I4P
               if (.not. line_option(tokens, i, line, iostat, iomsg, self%figure%panels(self%figure%current)% &
                                     linecolors, self%symbols, host=self, dash_patterns=self%figure%dashes)) return
            enddo
            if (allocated(line%pt)) label%pt = line%pt
            if (allocated(line%ps)) label%ps = line%ps
         elseif (word == 'nopoint') then
            label%point = .false.
         elseif (word == 'boxed' .and. option == 'label') then
            ! in text box style 0, or `bs N`: on the background when that style is drawn (gnuplot's svg)
            block
               integer(I4P) :: bs !< Text box style.

               bs = 0_I4P
               if (i < size(tokens, kind=I4P)) then
                  if (tokens(i + 1_I4P)%text == 'bs') then
                     i = i + 1_I4P
                     if (.not. next_integer(tokens, i, bs, iostat, iomsg, self%symbols, host=self)) return
                     if (bs < 0_I4P .or. bs > 3_I4P) then
                        call fail('set label: boxed bs N: N from 0 to 3', iostat, iomsg)
                        return
                     endif
                  endif
               endif
               label%boxed = self%textbox_drawn(bs)
            endblock
         elseif (word == 'noboxed' .and. option == 'label') then
            label%boxed = .false.
         elseif (word == 'offset') then
            ! `offset [SYS] X, [SYS] Y`: character by default, the second in the first's system unless given (gnuplot)
            label%offset_system = 'character'
            call pair_systems(label%offset, label%offset_system)
         elseif (word == 'font') then
            if (.not. font_spec(self, tokens, i, label%font, iostat, iomsg)) then
               iomsg = 'set label: '//iomsg
               return
            endif
         elseif (keyword(word, 'noenhanced', 5_I4P) .or. keyword(word, 'enhanced', 3_I4P)) then
            ! gnuplot's noenh$anced, enh$anced
            label%plain = word(1:2) == 'no'
         else
            call fail('set label: unsupported option "'//word//'"', iostat, iomsg)
            return
         endif
         if (iostat /= 0_I4P) return
         i = i + 1_I4P
      enddo
      endsubroutine label_words

      subroutine arrow_words
      !< The words of `set arrow`.
      real(R8P)        :: size2(2) !< Head length and angle.
      character(len=9) :: second   !< System of the angle (ignored).

      do while (i <= size(tokens, kind=I4P))
         word = tokens(i)%text
         if (word == 'from') then
            call position(arrow%from)
            placed = .true.
         elseif (word == 'to' .or. word == 'rto') then
            call position(arrow%to)
            arrow%relative = word == 'rto'
            arrow%polar = .false.
         elseif (word == 'length') then
            ! gnuplot `length [SYS] L angle A`: the tip from the tail
            arrow%span_system = 'first'
            call coordinate(arrow%span, arrow%span_system)
            if (iostat /= 0_I4P) return
            if (i + 2_I4P > size(tokens, kind=I4P)) then
               call fail('set arrow: length L angle A expected', iostat, iomsg)
               return
            endif
            if (tokens(i + 1_I4P)%text /= 'angle') then
               call fail('set arrow: length L angle A expected', iostat, iomsg)
               return
            endif
            i = i + 1_I4P
            second = 'first'
            call coordinate(arrow%direction, second)
            if (iostat /= 0_I4P) return
            arrow%polar = .true.
            arrow%relative = .false.
         elseif (is_word(word, 'nohead head backhead heads')) then
            arrow%head = merge(0_I4P, merge(1_I4P, merge(2_I4P, 3_I4P, word == 'backhead'), word == 'head'), &
                               word == 'nohead')
         elseif (word == 'size') then
            ! `[SYS] L,A`, as pair reads it: written out here, since nvfortran 26.9 -O2 skipped the angle read
            ! through pair in this procedure (bug 24, depending on unrelated procedures of the module)
            arrow%length_system = 'first'
            size2 = 0.0_R8P
            call coordinate(size2(1), arrow%length_system)
            if (iostat /= 0_I4P) return
            if (i < size(tokens, kind=I4P)) then
               if (tokens(i + 1_I4P)%kind == TOKEN_COMMA) then
                  i = i + 1_I4P
                  second = arrow%length_system
                  call coordinate(size2(2), second)
                  if (iostat /= 0_I4P) return
               endif
            endif
            arrow%length = size2(1)
            if (size2(2) /= 0.0_R8P) arrow%angle = size2(2)
            ! a back angle is read and ignored
            if (i < size(tokens, kind=I4P)) then
               if (tokens(i + 1_I4P)%kind == TOKEN_COMMA) i = i + 2_I4P
            endif
         elseif (is_word(word, 'filled empty nofilled noborder') .or. keyword(word, 'filled', 3_I4P)) then
            ! `fill` abbreviates filled (gnuplot's fil$led)
            arrow%fill = word
            if (keyword(word, 'filled', 3_I4P)) arrow%fill = 'filled'
         elseif (word == 'ls' .or. keyword(word, 'linestyle', 5_I4P)) then
            ! the color, width and dashes of line style N
            block
               integer(I4P)            :: n     !< Line style.
               type(line_style_object) :: probe !< Its line.

               if (.not. next_integer(tokens, i, n, iostat, iomsg, self%symbols, host=self)) return
               call apply_line_style(self%line_styles, n, probe, self%figure%panels(self%figure%current)%linecolors)
               if (allocated(probe%lc)) arrow%color = probe%lc
               if (allocated(probe%lw)) arrow%lw = probe%lw
               if (allocated(probe%dt)) then
                  block
                     type(style_object) :: dashes !< Line of the dash type.

                     dashes%dashtype = probe%dt
                     dashes%linewidth = arrow%lw
                     arrow%dashes = dashes%dasharray(self%figure%dashes)
                  endblock
               endif
            endblock
         elseif (word == 'front' .or. word == 'back') then
            arrow%front = word == 'front'
         elseif (is_line_option(word)) then
            if (.not. line_option(tokens, i, line, iostat, iomsg, self%figure%panels(self%figure%current)%linecolors, &
                                  self%symbols, host=self, dash_patterns=self%figure%dashes)) return
            if (allocated(line%lc)) arrow%color = line%lc
            if (allocated(line%lw)) arrow%lw = line%lw
            if (allocated(line%dt)) then
               block
                  type(style_object) :: dashes !< Line of the dash type.

                  dashes%dashtype = line%dt
                  dashes%linewidth = arrow%lw
                  arrow%dashes = dashes%dasharray(self%figure%dashes)
               endblock
            endif
         elseif (word == 'fixed') then
            ! a sized head keeps its size on a short arrow (gnuplot's)
            arrow%fixed = .true.
         elseif ((word == 'as' .or. word == 'arrowstyle') .and. option == 'arrow') then
            call apply_arrow_style
         elseif (word == 'default' .and. option == 'style arrow') then
            ! by components: nvfortran 26.9 stops on constructors of types holding deferred-length characters
            block
               type(arrow_object) :: fresh !< gnuplot's default arrow.

               fresh%tag = arrow%tag
               fresh%color = ''
               fresh%dashes = ''
               arrow = fresh
            endblock
         else
            call fail('set '//option//': unsupported option "'//word//'"', iostat, iomsg)
            return
         endif
         if (iostat /= 0_I4P) return
         i = i + 1_I4P
      enddo
      endsubroutine arrow_words

      subroutine object_words
      !< The words of `set object`.
      real(R8P)                     :: size2(2) !< Width and height.
      character(len=9)              :: system   !< System of a size.
      character(len=9)              :: second_system !< System of a size's second number.
      character(len=:), allocatable :: bad      !< Unknown fill word.
      character(len=:), allocatable :: fill     !< Fill words.
      type(place_object)            :: corner   !< A corner.
      type(place_object)            :: vertices(1) !< A vertex to push.

      do while (i <= size(tokens, kind=I4P))
         word = tokens(i)%text
         if (keyword(word, 'rectangle', 4_I4P) .or. is_word(word, 'circle ellipse polygon')) then
            if (keyword(word, 'rectangle', 4_I4P)) word = 'rectangle'
            if (kind_set .and. trim(object%kind) /= word) then
               ! another kind: a new object of that kind, its style the default
               object%kind = word
               call default_object(object)
               if (allocated(object%points)) deallocate(object%points)
               call default_object_style(object)
            elseif (.not. kind_set) then
               object%kind = word
               call default_object_style(object)
            endif
            ! the same kind again: the object as it is, the options given changing it (gnuplot's)
            object%kind = word
            kind_set = .true.
         elseif (word == 'from') then
            call position(p)
            if (iostat /= 0_I4P) return
            if (allocated(object%points)) deallocate(object%points)
            allocate(object%points(1))
            object%points(1) = p
            object%sized = .false.
         elseif (word == 'to' .or. word == 'rto') then
            if (.not. allocated(object%points)) then
               call fail('set object: to needs a from first', iostat, iomsg)
               return
            endif
            call position(p)
            if (iostat /= 0_I4P) return
            if (word == 'rto') then
               corner = object%points(size(object%points))
               p%x = corner%x + p%x
               p%y = corner%y + p%y
               p%sx = corner%sx
               p%sy = corner%sy
            endif
            vertices(1) = p
            object%points = [object%points, vertices]
         elseif (word == 'at' .or. word == 'center' .or. word == 'centre') then
            call position(p)
            if (iostat /= 0_I4P) return
            if (allocated(object%points)) deallocate(object%points)
            allocate(object%points(1))
            object%points(1) = p
            if (trim(object%kind) == 'rectangle') object%sized = .true.
         elseif (word == 'size' .or. (word == 'radius' .and. trim(object%kind) == 'circle')) then
            ! `radius R` names a circle's size, as gnuplot; in `first` units unless written (not the centre's system),
            ! the second number in the first's unless written (gnuplot 6.0, probed)
            system = 'first'
            ! the two numbers inline: nvfortran 26.9 -O2 read a stale `i` in an internal subroutine (pair) right after
            ! its sibling (coordinate) advanced it, and missed the comma
            call coordinate(size2(1), system)
            if (iostat /= 0_I4P) return
            size2(2) = 0.0_R8P
            second_system = system
            if (i < size(tokens, kind=I4P)) then
               if (tokens(i + 1_I4P)%kind == TOKEN_COMMA) then
                  i = i + 1_I4P
                  call coordinate(size2(2), second_system)
                  if (iostat /= 0_I4P) return
               endif
            endif
            object%size%x = size2(1)
            object%size%y = size2(2)
            object%size%sx = system
            object%size%sy = second_system
            if (trim(object%kind) == 'rectangle') object%sized = .true.
         elseif (word == 'arc') then
            i = i + 1_I4P
            if (i > size(tokens, kind=I4P)) then
               call fail('set object: arc [A:B] expected', iostat, iomsg)
               return
            endif
            if (tokens(i)%kind /= TOKEN_RANGE .or. index(tokens(i)%text, ':') == 0) then
               call fail('set object: arc [A:B] expected', iostat, iomsg)
               return
            endif
            k = index(tokens(i)%text, ':', kind=I4P)
            call range_value(self, trim(adjustl(tokens(i)%text(1:k - 1_I4P))), object%arc(1), iostat, iomsg)
            if (iostat == 0_I4P) call range_value(self, trim(adjustl(tokens(i)%text(k + 1_I4P:))), object%arc(2), iostat, &
                                                       iomsg)
         elseif (word == 'angle') then
            if (.not. next_real(tokens, i, object%angle, iostat, iomsg, self%symbols, host=self)) return
         elseif (word == 'units') then
            i = i + 1_I4P
            if (i <= size(tokens, kind=I4P)) then
               if (tokens(i)%text /= 'xy') then
                  call fail('set object: units xy only', iostat, iomsg)
                  return
               endif
            endif
         elseif (is_word(word, 'wedge nowedge')) then
            continue
         elseif (is_word(word, 'front back behind')) then
            object%layer = word
         elseif (keyword(word, 'depthorder', 5_I4P)) then
            ! gnuplot's LAYER_DEPTHORDER: a 3D polygon sorted with the pm3d quadrangles (`set pm3d depthorder`)
            object%layer = 'depth'
         elseif ((word == 'fc' .or. keyword(word, 'fillcolor', 5_I4P)) .and. i < size(tokens, kind=I4P) .and. &
                 is_word(tokens(min(i + 1_I4P, size(tokens, kind=I4P)))%text, 'ls linestyle')) then
            ! `fc ls N`: the color of line style N, its back that of N+1 (gnuplot's 2-sided coloring of depthorder)
            i = i + 1_I4P
            block
               real(R8P)               :: v     !< Style number.
               type(line_style_object) :: probe !< A style.

               if (.not. next_real(tokens, i, v, iostat, iomsg, self%symbols, host=self)) then
                  iomsg = 'set object: fc ls: '//iomsg
                  return
               endif
               call apply_line_style(self%line_styles, nint(v, I4P), probe, &
                                     self%figure%panels(self%figure%current)%linecolors)
               if (allocated(probe%lc)) then
                  if (index(probe%lc, '*') /= 1) object%style%color = probe%lc
               endif
               probe = line_style_object()
               call apply_line_style(self%line_styles, nint(v, I4P) + 1_I4P, probe, &
                                     self%figure%panels(self%figure%current)%linecolors)
               if (allocated(probe%lc)) then
                  if (index(probe%lc, '*') /= 1) object%back_color = probe%lc
               endif
               if (trim(object%kind) /= 'rectangle' .and. allocated(object%style%border_color)) &
                  deallocate(object%style%border_color)
            endblock
         elseif (word == 'clip' .or. word == 'noclip') then
            object%clip = word == 'clip'
         elseif (word == 'fc' .or. keyword(word, 'fillcolor', 5_I4P)) then
            block
               character(len=:), allocatable :: color !< Fill color.

               call color_words(color)
               if (iostat /= 0_I4P) return
               if (color == 'bgnd') color = 'white'
               object%style%color = color
               if (trim(object%kind) /= 'rectangle' .and. allocated(object%style%border_color)) &
                  deallocate(object%style%border_color)
            endblock
         elseif (word == 'fs' .or. keyword(word, 'fillstyle', 5_I4P)) then
            fill = ''
            do while (i < size(tokens, kind=I4P))
               ! the fill words, `border lc COLOR` and `border lt N` included
               if (is_annotation_word(tokens(i + 1_I4P)%text) .and. .not. is_word(tokens(i + 1_I4P)%text, &
                   'empty noborder') .and. .not. (is_word(tokens(i + 1_I4P)%text, 'lc linecolor rgb rgbcolor') .and. &
                   (keyword(tokens(i)%text, 'border', 2_I4P) .or. is_word(tokens(i)%text, 'lc linecolor'))) .and. &
                   .not. (is_word(tokens(i + 1_I4P)%text, 'lt linetype') .and. keyword(tokens(i)%text, 'border', 2_I4P))) &
                  exit
               i = i + 1_I4P
               if (tokens(i)%kind == TOKEN_STRING) then
                  fill = fill//' "'//tokens(i)%text//'"'
               elseif ((tokens(i - 1_I4P)%text == 'pattern' .or. tokens(i - 1_I4P)%text == 'solid') .and. &
                       tokens(i)%kind == TOKEN_WORD .and. verify(tokens(i)%text(1:1), '0123456789.') /= 0 .and. &
                       .not. is_annotation_word(tokens(i)%text) .and. &
                       .not. is_word(tokens(i)%text, 'border noborder transparent solid pattern empty')) then
                  ! the density or pattern an expression (`fs pattern o` in a loop over o), its value; a word that is
                  ! no constant as it is
                  block
                     real(R8P)         :: v    !< Value.
                     integer(I4P)      :: k    !< Token.
                     character(len=32) :: text !< Its text.

                     k = i - 1_I4P
                     if (next_real(tokens, k, v, iostat, iomsg, self%symbols, host=self)) then
                        i = k
                        write(text, '(G0)') v
                        fill = fill//' '//trim(adjustl(text))
                     else
                        iostat = 0_I4P
                        fill = fill//' '//tokens(i)%text
                     endif
                  endblock
               else
                  fill = fill//' '//tokens(i)%text
               endif
               ! the color after lc [rgb]
               if (is_word(tokens(i)%text, 'lc linecolor rgb rgbcolor') .and. i < size(tokens, kind=I4P)) then
                  if (tokens(i + 1_I4P)%kind == TOKEN_STRING .or. .not. is_annotation_word(tokens(i + 1_I4P)%text)) &
                     then
                     if (.not. is_word(tokens(i + 1_I4P)%text, 'rgb rgbcolor')) then
                        i = i + 1_I4P
                        if (tokens(i)%kind == TOKEN_STRING) then
                           fill = fill//' "'//tokens(i)%text//'"'
                        else
                           fill = fill//' '//tokens(i)%text
                        endif
                     endif
                  endif
               endif
            enddo
            call fill_style(fill, object%style, bad)
            if (len(bad) > 0) then
               call fail('set object: unsupported fill style "'//bad//'"', iostat, iomsg)
               return
            endif
         elseif (word == 'lw' .or. keyword(word, 'linewidth', 5_I4P)) then
            if (.not. next_real(tokens, i, object%style%linewidth, iostat, iomsg, self%symbols, host=self)) return
         elseif (word == 'dt' .or. keyword(word, 'dashtype', 5_I4P)) then
            if (.not. next_integer(tokens, i, k, iostat, iomsg, self%symbols, host=self)) return
            if (k < 1_I4P .or. k > 5_I4P) then
               call fail('set '//option//': dash types 1 to 5', iostat, iomsg)
               return
            endif
            object%style%dashtype = k
         elseif (word == 'default') then
            call default_object_style(object)
         else
            call fail('set '//option//': unsupported option "'//word//'"', iostat, iomsg)
            return
         endif
         if (iostat /= 0_I4P) return
         i = i + 1_I4P
      enddo
      if (.not. allocated(object%points)) return
      select case (trim(object%kind))
      case ('rectangle')
         if (.not. object%sized .and. size(object%points) /= 2) then
            call fail('set object: a rectangle is from POS to POS, or at POS size W,H', iostat, iomsg)
         endif
      case ('circle')
         if (object%size%x <= 0.0_R8P) object%size%x = 1.0_R8P
      case ('polygon')
         if (size(object%points) < 3) call fail('set object: a polygon has 3 vertices at least', iostat, iomsg)
      endselect
      endsubroutine object_words

      subroutine color_words(color, palette_ok)
      !< A color after `tc`, `fc` (token `i`): `rgb "color"`, `"color"`, `lt N`, `N`, `bgnd`, `black`; `i` left on its
      !< last token; with `palette_ok` (a label's `tc`), `palette z|cb V|frac F` as its marker, the value in
      !< `palette_read`.
      character(len=:), allocatable, intent(out) :: color !< Color.
      logical, optional,             intent(in)  :: palette_ok !< Palette colors read.
      type(token_object), allocatable            :: copy(:) !< Tokens with `lc` for the color word.
      type(line_style_object)                    :: probe   !< Color read.

      color = ''
      if (i >= size(tokens, kind=I4P)) then
         call fail('set '//option//': '//tokens(i)%text//' needs a color', iostat, iomsg)
         return
      endif
      if (is_word(tokens(i + 1_I4P)%text, 'bgnd black')) then
         i = i + 1_I4P
         color = merge('white', 'black', tokens(i)%text == 'bgnd')
         return
      endif
      ! `def[ault]`: the default text color (gnuplot's TC_DEFAULT)
      if (keyword(tokens(i + 1_I4P)%text, 'default', 3_I4P)) then
         i = i + 1_I4P
         return
      endif
      if (keyword(tokens(i + 1_I4P)%text, 'linetype', 5_I4P) .or. tokens(i + 1_I4P)%text == 'lt') i = i + 1_I4P
      copy = tokens
      if (.not. (copy(i)%text == 'lt' .or. keyword(copy(i)%text, 'linetype', 5_I4P))) copy(i)%text = 'lc'
      if (.not. line_option(copy, i, probe, iostat, iomsg, self%figure%panels(self%figure%current)%linecolors, &
                            self%symbols, host=self, dash_patterns=self%figure%dashes)) return
      if (allocated(probe%lc)) color = probe%lc
      palette_read = probe%palette
      if (present(palette_ok)) then
         if (palette_ok .and. index(color, '*palette') == 1) return
      endif
      if (index(color, '*') == 1) then
         call fail('set '//option//': variable and palette colors do not apply', iostat, iomsg)
         return
      endif
      endsubroutine color_words

      subroutine default_object(shape)
      !< gnuplot's default object: no points, its kind's style.
      type(shape_object), intent(inout) :: shape !< Object.

      shape%sized = .false.
      shape%angle = 0.0_R8P
      shape%arc = [0.0_R8P, 360.0_R8P]
      shape%size = place_object()
      shape%layer = 'back'
      shape%clip = .true.
      call default_object_style(shape)
      endsubroutine default_object

      subroutine default_object_style(shape)
      !< gnuplot's default style of an object: a rectangle filled with the page color, bordered black; the others empty,
      !< black.
      type(shape_object), intent(inout) :: shape !< Object.

      shape%style = style_object()
      shape%style%border = .true.
      if (trim(shape%kind) == 'rectangle' .and. option /= 'style rectangle') then
         ! `set style rectangle`
         shape%style = self%rectangle_style%style
      elseif (trim(shape%kind) == 'rectangle') then
         shape%style%fill = FILL_SOLID
         shape%style%density = 1.0_R8P
         shape%style%color = 'white'
         shape%style%border_color = 'black'
      else
         shape%style%color = 'black'
      endif
      endsubroutine default_object_style
   endsubroutine annotation_option


   subroutine wall_option(self, tokens, iostat, iomsg)
   !< gnuplot `set wall [y0|x0|y1|x1|z0] [fs ...] [fc C] [lw W] ...`: the grid walls of a 3D view, polygons over the
   !< planes x = 0, y = 0, x = 1, y = 1, z = 0 of the graph, drawn behind or in front of the plot as they face (gnuplot's
   !< LAYER_FRONTBACK); half transparent, bordered in black, in gnuplot's colors by default. Bare, y0, x0 and z0 on. Read as a
   !< `set object polygon` of graph corners (its options), kept apart from the objects.
   class(script_state), intent(inout) :: self      !< Interpreter.
   type(token_object),   intent(in)    :: tokens(:) !< Tokens, `wall` first.
   integer(I4P),         intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out) :: iomsg !< Error message.
   character(len=2), parameter :: NAMES(5) = ['y0', 'x0', 'y1', 'x1', 'z0'] !< gnuplot's wall tags, in order.
   character(len=*), parameter :: CORNERS(5) = [character(len=120) :: &
      'graph 0,graph 0,graph 0 to graph 0,graph 0,graph 1 to graph 1,graph 0,graph 1 to graph 1,graph 0,graph 0', &
      'graph 0,graph 0,graph 0 to graph 0,graph 1,graph 0 to graph 0,graph 1,graph 1 to graph 0,graph 0,graph 1', &
      'graph 0,graph 1,graph 0 to graph 1,graph 1,graph 0 to graph 1,graph 1,graph 1 to graph 0,graph 1,graph 1', &
      'graph 1,graph 0,graph 0 to graph 1,graph 0,graph 1 to graph 1,graph 1,graph 1 to graph 1,graph 1,graph 0', &
      'graph 0,graph 0,graph 0 to graph 1,graph 0,graph 0 to graph 1,graph 1,graph 0 to graph 0,graph 1,graph 0'] !< As
                                                                                                    !< gnuplot's.
   character(len=*), parameter :: COLORS(5) = [character(len=7) :: '#cdb79e', '#228b22', '#cdb79e', '#228b22', &
                                                '#a0b6cd'] !< gnuplot's WALL_Y_COLOR, WALL_X_COLOR, WALL_Z_COLOR.
   integer(I4P), parameter     :: TAG = 2000000000_I4P !< A tag no script uses, the wall built as an object.
   type(token_object), allocatable :: built(:) !< The object command.
   character(len=:), allocatable   :: text     !< Its text.
   integer(I4P)                    :: k, i, j  !< Counters.

   iostat = 0_I4P
   iomsg = ''
   if (size(tokens) == 1) then
      do k = 1_I4P, 5_I4P
         if (k == 3_I4P .or. k == 4_I4P) cycle
         call build(k, 2_I4P)
         if (iostat /= 0_I4P) return
      enddo
      return
   endif
   k = 0_I4P
   do i = 1_I4P, 5_I4P
      if (tokens(2)%text == NAMES(i)) k = i
   enddo
   if (k == 0_I4P) then
      call fail('set wall: y0, x0, y1, x1 or z0 expected, found "'//tokens(2)%text//'"', iostat, iomsg)
      return
   endif
   call build(k, 3_I4P)
   contains
      subroutine build(w, first)
      !< Wall `w` from its corners, gnuplot's default style and the options from token `first`.
      integer(I4P), intent(in) :: w     !< Wall.
      integer(I4P), intent(in) :: first !< First option token.

      text = 'object 2000000000 polygon from '//trim(CORNERS(w))//' to '// &
             trim(CORNERS(w)(1:index(CORNERS(w), ' to ') - 1))//' fs transparent solid 0.5 border fc rgb "'// &
             COLORS(w)//'"'
      do j = first, size(tokens, kind=I4P)
         if (tokens(j)%kind == TOKEN_STRING) then
            text = text//' "'//tokens(j)%text//'"'
         else
            text = text//' '//tokens(j)%text
         endif
      enddo
      call tokenize(text, built, iostat, iomsg)
      if (iostat /= 0_I4P) return
      call annotation_option(self, built, iostat, iomsg)
      if (iostat /= 0_I4P) then
         iomsg = 'set wall: '//iomsg
         return
      endif
      associate(panel => self%figure%panels(self%figure%current))
         do j = 1_I4P, size(panel%objects, kind=I4P)
            if (panel%objects(j)%tag /= TAG) cycle
            if (.not. allocated(panel%walls)) allocate(panel%walls(5))
            panel%walls(w) = panel%objects(j)
            panel%walls(w)%layer = 'fb'
            ! a wall's border black unless a color is given (gnuplot's WALL_* default: BLACK_COLORSPEC)
            if (panel%walls(w)%style%border) then
               if (.not. allocated(panel%walls(w)%style%border_color)) then
                  panel%walls(w)%style%border_color = 'black'
               elseif (len(panel%walls(w)%style%border_color) == 0) then
                  panel%walls(w)%style%border_color = 'black'
               endif
            endif
            panel%wall_on(w) = .true.
            panel%objects = [panel%objects(1:j - 1), panel%objects(j + 1:)]
            exit
         enddo
      endassociate
      endsubroutine build
   endsubroutine wall_option


   subroutine voxel_option(self, tokens, iostat, iomsg)
   !< gnuplot 6.0's `set vgrid $name [size N]` (a new grid of N x N x N zeros, N 10..256, 100 by default, or the grid
   !< of that name kept, made active), `set vxrange|vyrange|vzrange [min:max]` (of the active grid) and
   !< `set isosurface [mixed|triangles] [noinsidecolor|insidecolor N]`. `tokens` from the option.
   class(script_state),          intent(inout) :: self      !< Interpreter.
   type(token_object),            intent(in)    :: tokens(:) !< Option tokens.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   type(vgrid_object), allocatable              :: more(:)   !< Grids, one more.
   type(value_object)                           :: v         !< A value.
   real(R8P)                                    :: ends(2)   !< Range ends.
   integer(I4P)                                 :: k, n, c, a !< Counters, size, colon, axis.
   character(len=:), allocatable                :: text      !< A range end.

   iostat = 0_I4P
   if (keyword(tokens(1)%text, 'vgrid', 5_I4P)) then
      if (size(tokens) < 2) then
         call fail('syntax: set vgrid $<gridname> {size N}', iostat, iomsg)
         return
      endif
      if (tokens(2)%text(1:1) /= '$') then
         call fail('syntax: set vgrid $<gridname> {size N}', iostat, iomsg)
         return
      endif
      k = vgrid_index(self, tokens(2)%text)
      n = 100_I4P
      if (k > 0_I4P) n = self%vgrids(k)%n
      if (size(tokens) >= 4) then
         if (tokens(3)%text == 'size') then
            call self%symbols%evaluate_constant(tokens(4)%text, v, iostat, iomsg, host=self)
            if (iostat /= 0_I4P) return
            if (v%is_int) then
               n = int(v%i, I4P)
            else
               n = int(v%r, I4P)
            endif
         endif
      endif
      if (n < 10_I4P .or. n > 256_I4P) then
         call fail('vgrid size must be an integer between 10 and 256', iostat, iomsg)
         return
      endif
      if (k == 0_I4P) then
         if (.not. allocated(self%vgrids)) allocate(self%vgrids(0))
         allocate(more(size(self%vgrids) + 1))
         more(1:size(self%vgrids)) = self%vgrids
         call move_alloc(more, self%vgrids)
         k = size(self%vgrids, kind=I4P)
         self%vgrids(k)%name = tokens(2)%text
      endif
      call self%vgrids(k)%resize(n)
      self%vgrid_active = k
   elseif (keyword(tokens(1)%text, 'isosurface', 7_I4P)) then
      do k = 2_I4P, size(tokens, kind=I4P)
         if (keyword(tokens(k)%text, 'triangles', 6_I4P)) self%iso_triangles = .true.
         if (keyword(tokens(k)%text, 'mixed', 3_I4P)) self%iso_triangles = .false.
         if (keyword(tokens(k)%text, 'noinsidecolor', 7_I4P)) self%iso_inside = 0_I4P
         if (keyword(tokens(k)%text, 'insidecolor', 6_I4P)) then
            self%iso_inside = 1_I4P
            if (k < size(tokens, kind=I4P)) then
               call self%symbols%evaluate_constant(tokens(k + 1_I4P)%text, v, iostat, iomsg, host=self)
               if (iostat == 0_I4P .and. v%is_int) self%iso_inside = int(v%i, I4P)
               iostat = 0_I4P
            endif
         endif
      enddo
   else
      ! set vxrange|vyrange|vzrange [min:max]
      if (self%vgrid_active < 1_I4P) then
         call fail('no voxel grid is active', iostat, iomsg)
         return
      endif
      a = index('xyz', tokens(1)%text(2:2))
      if (size(tokens) < 2) return
      if (tokens(2)%kind /= TOKEN_RANGE) return
      c = index(tokens(2)%text, ':')
      if (c == 0) return
      do k = 1_I4P, 2_I4P
         if (k == 1_I4P) then
            text = trim(adjustl(tokens(2)%text(1:c - 1)))
         else
            text = trim(adjustl(tokens(2)%text(c + 1:)))
         endif
         call self%symbols%evaluate_constant(text, v, iostat, iomsg, host=self)
         if (iostat /= 0_I4P) return
         if (v%is_int) then
            ends(k) = real(v%i, R8P)
         else
            ends(k) = v%r
         endif
      enddo
      self%vgrids(self%vgrid_active)%lo(a) = ends(1)
      self%vgrids(self%vgrid_active)%hi(a) = ends(2)
      self%vgrids(self%vgrid_active)%ranged(a) = .true.
   endif
   endsubroutine voxel_option


   subroutine voxel_statement(self, command, tokens, statement, iostat, iomsg)
   !< gnuplot 6.0's `unset vgrid $name` (its storage freed; no grid active if it was), `vclear [$name]` (its values
   !< zeroed, the active grid's by default), `voxel(x,y,z) = value` (the grid point of (x,y,z): out of the ranges a
   !< warning, gnuplot's, nothing set) and `vfill`/`vgfill SOURCE using x:y:z:radius:(density)` (voxelgrid.c: the
   !< density added to each grid point within the radius of each point, `VoxelDistance` and `GridDistance` its
   !< distances when the density is evaluated; vgfill's radius in grid units). The `vfill` rows are read as `plot ...
   !< with table` reads them, every source and option of a plot (`sample [t=a:b] '+'`, datablocks, files, `'-'`).
   class(script_state),          intent(inout) :: self      !< Interpreter.
   character(len=*),              intent(in)    :: command   !< Command word.
   type(token_object),            intent(in)    :: tokens(:) !< Statement tokens.
   character(len=*),              intent(in)    :: statement !< Statement text.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   type(value_object)                           :: v         !< A value.
   real(R8P)                                    :: p(3)      !< A point.
   integer(I4P)                                 :: k, u, depth, a, b !< Counters, `using` token, parenthesis depth.
   integer(I8P)                                 :: c         !< Grid point.
   character(len=:), allocatable                :: text      !< Text.
   character(len=:), allocatable                :: parts(:)  !< `using` fields.

   iostat = 0_I4P
   select case (command)
   case ('unset')
      if (size(tokens) < 3) then
         call fail('syntax: unset vgrid $<gridname>', iostat, iomsg)
         return
      endif
      k = vgrid_index(self, tokens(3)%text)
      if (k == 0_I4P) then
         call fail('no such vgrid', iostat, iomsg)
         return
      endif
      self%vgrids(k)%name = ''
      self%vgrids(k)%n = 0_I4P
      if (allocated(self%vgrids(k)%v)) deallocate(self%vgrids(k)%v)
      if (self%vgrid_active == k) self%vgrid_active = 0_I4P
   case ('vclear')
      k = self%vgrid_active
      if (size(tokens) >= 2) then
         k = vgrid_index(self, tokens(2)%text)
         if (k == 0_I4P) then
            call fail('no such voxel grid', iostat, iomsg)
            return
         endif
      endif
      if (k > 0_I4P) then
         if (allocated(self%vgrids(k)%v)) self%vgrids(k)%v = 0.0_R4P
      endif
   case ('voxel')
      call vgrid_ranges(self, iostat, iomsg)
      if (iostat /= 0_I4P) return
      ! voxel(x,y,z) = value: the three coordinates within the parentheses, the value after the `=`
      a = index(statement, '(')
      depth = 0_I4P
      b = 0_I4P
      do k = a, len(statement, kind=I4P)
         if (statement(k:k) == '(') depth = depth + 1_I4P
         if (statement(k:k) == ')') depth = depth - 1_I4P
         if (depth == 0_I4P) then
            b = k
            exit
         endif
      enddo
      if (a == 0_I4P .or. b == 0_I4P .or. index(statement(b:), '=') == 0) then
         call fail('syntax: voxel(x,y,z) = newvalue', iostat, iomsg)
         return
      endif
      parts = split_top(statement(a + 1:b - 1), ',')
      if (size(parts) /= 3) then
         call fail('syntax: voxel(x,y,z) = newvalue', iostat, iomsg)
         return
      endif
      do k = 1_I4P, 3_I4P
         call self%symbols%evaluate_constant(trim(parts(k)), v, iostat, iomsg, host=self)
         if (iostat /= 0_I4P) return
         p(k) = merge(real(v%i, R8P), v%r, v%is_int)
      enddo
      text = statement(b + index(statement(b:), '='):)
      call self%symbols%evaluate_constant(text, v, iostat, iomsg, host=self)
      if (iostat /= 0_I4P) return
      associate(g => self%vgrids(self%vgrid_active))
         c = g%cell(p)
         if (c == 0_I8P) then
            write(error_unit, '(A)') 'warning: voxel out of range'
         else
            g%v(c) = real(merge(real(v%i, R8P), v%r, v%is_int), R4P)
         endif
      endassociate
   case ('vfill', 'vgfill')
      if (self%vgrid_active < 1_I4P) then
         call fail('No current voxel grid', iostat, iomsg)
         return
      endif
      call vgrid_ranges(self, iostat, iomsg)
      if (iostat /= 0_I4P) return
      u = 0_I4P
      do k = 2_I4P, size(tokens, kind=I4P) - 1_I4P
         if (tokens(k)%kind == TOKEN_WORD .and. keyword(tokens(k)%text, 'using', 1_I4P)) u = k
      enddo
      if (u == 0_I4P) then
         call fail(command//': using x:y:z:radius:(density) expected', iostat, iomsg)
         return
      endif
      do k = 2_I4P, size(tokens, kind=I4P)
         if (tokens(k)%kind == TOKEN_WORD .and. keyword(tokens(k)%text, 'with', 1_I4P)) then
            call fail(command//' does not support ''with'' options', iostat, iomsg)
            return
         endif
      enddo
      parts = split_top(tokens(u + 1_I4P)%text, ':')
      if (size(parts) /= 5) then
         call fail(command//': using x:y:z:radius:(density) expected', iostat, iomsg)
         return
      endif
      text = trim(adjustl(parts(5)))
      if (text(1:1) /= '(') then
         call fail('5th user spec to vfill must be an expression', iostat, iomsg)
         return
      endif
      call fill_grid(self, tokens, statement, u, parts, command == 'vgfill', iostat, iomsg)
   endselect
   endsubroutine voxel_statement


   subroutine fill_grid(self, tokens, statement, u, parts, grid_units, iostat, iomsg)
   !< For vfill — the rows of the source read with the first four `using` fields at full precision (a `plot ... with table`
   !< into a datablock), then for each point the grid points within its radius incremented by the density (the fifth
   !< field), `VoxelDistance` and `GridDistance` set to their distances when it is evaluated (gnuplot's modify_voxels:
   !< single precision sums; a point out of the grid's ranges ignored).
   class(script_state),          intent(inout) :: self       !< Interpreter.
   type(token_object),            intent(in)    :: tokens(:)  !< Statement tokens.
   character(len=*),              intent(in)    :: statement  !< Statement text (the tokens' positions).
   integer(I4P),                  intent(in)    :: u          !< `using` token.
   character(len=*),              intent(in)    :: parts(:)   !< `using` fields.
   logical,                       intent(in)    :: grid_units !< vgfill.
   integer(I4P),                  intent(out)   :: iostat     !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg      !< Error message.
   type(token_object), allocatable              :: items(:)   !< The plot items.
   type(token_object)                           :: t          !< A token.
   type(token_object), allocatable              :: set_words(:) !< `set table $__vfill`.
   type(expression_object)                      :: density    !< The density.
   type(expression_object)                      :: probe      !< Assignments making the distances run-time names.
   character(len=:), allocatable                :: rows       !< The datablock.
   character(len=:), allocatable                :: field      !< A field at full precision.
   real(R8P)                                    :: q(4)       !< A row: x, y, z, radius.
   integer(I8P), allocatable                    :: nearby(:)  !< Grid points within the radius.
   real(R8P), allocatable                       :: distance(:), grid_distance(:) !< Their distances.
   logical                                      :: found      !< Datablock found.
   integer(I4P)                                 :: k, a, b, ios !< Counters, line ends, status.
   integer(I8P)                                 :: j          !< Grid point counter.
   real(R8P)                                    :: d          !< Density.

   iostat = 0_I4P
   ! the four fields as full precision strings (`with table` writes strings as they are)
   allocate(items(0))
   do k = 2_I4P, u
      call push(items, tokens(k))
   enddo
   t = tokens(u + 1_I4P)
   t%text = ''
   do k = 1_I4P, 4_I4P
      field = trim(adjustl(parts(k)))
      if (verify(field, '0123456789') == 0) field = 'column('//field//')'
      t%text = t%text//merge(':', ' ', k > 1_I4P)//'(sprintf("%.17g",'//field//'))'
   enddo
   t%text = trim(adjustl(t%text))
   call push(items, t)
   t%text = 'with'
   call push(items, t)
   t%text = 'table'
   call push(items, t)
   do k = u + 2_I4P, size(tokens, kind=I4P)
      call push(items, tokens(k))
   enddo
   allocate(set_words(2))
   set_words(1) = t
   set_words(1)%text = 'table'
   set_words(2) = t
   set_words(2)%text = '$__vfill'
   call self%set_command(set_words, iostat, iomsg)
   if (iostat /= 0_I4P) return
   call self%plot_command(items, statement, iostat, iomsg)
   deallocate(set_words)
   allocate(set_words(1))
   set_words(1) = t
   set_words(1)%text = 'table'
   call self%unset_command(set_words, ios, field)
   if (iostat /= 0_I4P) return
   call self%symbols%string_of('$__vfill', rows, found)
   if (.not. found) return
   ! the density, the distances read when it runs
   call probe%compile('(VoxelDistance = 0, GridDistance = 0)', ios, field, symbols=self%symbols)
   call self%symbols%learn_assigned(probe)
   call self%symbols%set_value('VoxelDistance', 0.0_R8P, is_int=.false.)
   call self%symbols%set_value('GridDistance', 0.0_R8P, is_int=.false.)
   call density%compile(trim(adjustl(parts(5))), iostat, iomsg, degrees=self%figure%panels(self%figure%current)%degrees, &
                        symbols=self%symbols)
   if (iostat /= 0_I4P) then
      iomsg = 'vfill: '//iomsg
      return
   endif
   associate(g => self%vgrids(self%vgrid_active))
      a = 1_I4P
      do while (a <= len(rows, kind=I4P))
         b = index(rows(a:), new_line('a'), kind=I4P)
         if (b == 0_I4P) then
            b = len(rows, kind=I4P) + 1_I4P
         else
            b = a + b - 1_I4P
         endif
         read(rows(a:b - 1_I4P), *, iostat=ios) q
         a = b + 1_I4P
         if (ios /= 0_I4P) cycle
         ! points out of the grid's ranges ignored (gnuplot's)
         if (any(q(1:3) < g%lo) .or. any(q(1:3) > g%hi)) cycle
         call g%neighbours(q(1:3), q(4), grid_units, nearby, distance, grid_distance)
         do j = 1_I8P, size(nearby, kind=I8P)
            call self%symbols%set_value('VoxelDistance', distance(j), is_int=.false.)
            call self%symbols%set_value('GridDistance', grid_distance(j), is_int=.false.)
            d = density%evaluate([real(R8P) ::], 0_I4P, host=self)
            g%v(nearby(j)) = real(real(g%v(nearby(j)), R8P) + d, R4P)
         enddo
      enddo
   endassociate
   endsubroutine fill_grid


   subroutine voxel_items(self, tokens, items, iostat, iomsg)
   !< The splot items of voxel grids as datablocks (gnuplot 6.0's vplot.c): `$grid with points|dots [above L]` the grid
   !< points above L (0 by default; dots without a style, gnuplot's), x, y, z and the value, colored by it with
   !< `lc palette`; `$grid with isosurface level L` the facets of the surface of L (marching cubes, `set isosurface`'s
   !< mixed quadrangles and triangles or triangles only) as `with polygons`, in the item's color and the fill style.
   !< Each with a hidden item of the grid's corners, which autoscale the axes as gnuplot's grid ranges do.
   class(script_state),            intent(inout) :: self      !< Interpreter.
   type(token_object),              intent(in)    :: tokens(:) !< Plot tokens.
   type(token_object), allocatable, intent(out)   :: items(:)  !< Tokens, grids as datablocks.
   integer(I4P),                    intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable,   intent(out)   :: iomsg     !< Error message.
   type(token_object)                             :: t         !< A token.
   type(value_object)                             :: v         !< A value.
   character(len=:), allocatable                  :: style     !< The item's style.
   character(len=:), allocatable                  :: name      !< A datablock.
   character(len=:), allocatable                  :: rows      !< Its rows.
   character(len=128)                             :: cell      !< A row of numbers.
   real(R8P), allocatable                         :: x(:), y(:), z(:), w(:) !< Points.
   real(R8P), allocatable                         :: fx(:, :), fy(:, :), fz(:, :) !< Facets.
   real(R8P)                                      :: level     !< Level.
   logical                                        :: palette   !< `lc palette`.
   integer(I4P)                                   :: k, j, first, last, g, nf, c !< Counters.
   integer(I4P)                                   :: used      !< Characters of `rows` used.

   iostat = 0_I4P
   allocate(items(0))
   k = 1_I4P
   do while (k <= size(tokens, kind=I4P))
      ! an item: up to the next comma
      first = k
      last = size(tokens, kind=I4P)
      do j = k, size(tokens, kind=I4P)
         if (tokens(j)%kind == TOKEN_COMMA) then
            last = j - 1_I4P
            exit
         endif
      enddo
      g = 0_I4P
      do j = first, last
         if (tokens(j)%kind == TOKEN_RANGE) cycle
         if (tokens(j)%kind == TOKEN_WORD) g = vgrid_index(self, tokens(j)%text)
         exit
      enddo
      if (g == 0_I4P) then
         do j = first, min(last + 1_I4P, size(tokens, kind=I4P))
            call push(items, tokens(j))
         enddo
         k = last + 2_I4P
         cycle
      endif
      if (.not. all(self%vgrids(g)%ranged)) then
         call fail('splot: the voxel grid '//self%vgrids(g)%name//' has no ranges yet', iostat, iomsg)
         return
      endif
      call self%vgrids(g)%spacing
      style = 'dots'
      level = 0.0_R8P
      palette = .false.
      do j = first, last
         if (tokens(j)%kind /= TOKEN_WORD) cycle
         if (keyword(tokens(j)%text, 'with', 1_I4P) .and. j < last) style = tokens(j + 1_I4P)%text
         if (tokens(j)%text == 'palette') palette = .true.
         if ((tokens(j)%text == 'above' .or. tokens(j)%text == 'level') .and. j < last) then
            call self%symbols%evaluate_constant(tokens(j + 1_I4P)%text, v, iostat, iomsg, host=self)
            if (iostat /= 0_I4P) return
            level = merge(real(v%i, R8P), v%r, v%is_int)
         endif
      enddo
      self%binary_count = self%binary_count + 1_I4P
      name = '$__voxel'//int_str(int(self%binary_count, I8P))
      used = 0_I4P
      if (allocated(rows)) deallocate(rows)
      if (style == 'isosurface') then
         c = 0_I4P
         do j = first, last
            if (tokens(j)%text == 'level') c = j
         enddo
         if (c == 0_I4P) then
            call fail('isosurface requires a level', iostat, iomsg)
            return
         endif
         call self%vgrids(g)%isosurface(level, self%iso_triangles, fx, fy, fz, nf)
         do j = 1_I4P, nf
            do c = 1_I4P, 4_I4P
               write(cell, '(3(ES24.16E3,1X))') fx(c, j), fy(c, j), fz(c, j)
               call append_text(rows, used, trim(cell)//new_line('a'))
            enddo
            call append_text(rows, used, new_line('a'))
         enddo
         style = 'polygons'
      else
         call self%vgrids(g)%above(level, 1_I4P, x, y, z, w)
         do j = 1_I4P, size(x, kind=I4P)
            write(cell, '(4(ES16.8E3,1X))') x(j), y(j), z(j), w(j)
            call append_text(rows, used, trim(cell)//new_line('a'))
         enddo
         if (.not. keyword(style, 'points', 1_I4P)) style = 'dots'
      endif
      if (used == 0_I4P) then
         call self%symbols%set_string(name, '')
      else
         call self%symbols%set_string(name, rows(1:used))
      endif
      ! the item: the datablock, its using, its style, the item's other options
      t = tokens(first)
      t%kind = TOKEN_WORD
      t%quote = ' '
      t%text = name
      call push(items, t)
      t%text = 'using'
      call push(items, t)
      t%text = merge('1:2:3:4', '1:2:3  ', palette .and. style /= 'polygons')
      t%text = trim(t%text)
      call push(items, t)
      t%text = 'with'
      call push(items, t)
      t%text = style
      call push(items, t)
      j = first + 1_I4P
      c = 0_I4P
      do while (j <= last)
         if (tokens(j)%kind == TOKEN_WORD) then
            if (keyword(tokens(j)%text, 'with', 1_I4P) .or. tokens(j)%text == 'above' .or. &
                tokens(j)%text == 'level') then
               j = j + 2_I4P
               cycle
            endif
            if ((keyword(tokens(j)%text, 'linetype', 5_I4P) .or. tokens(j)%text == 'lt' .or. &
                 keyword(tokens(j)%text, 'linecolor', 5_I4P) .or. tokens(j)%text == 'lc') .and. j < last) c = j
         endif
         call push(items, tokens(j))
         j = j + 1_I4P
      enddo
      ! an isosurface filled in its line color (gnuplot's quad[0].c = the line color), not a polygon's border color:
      ! `fc` as the item's `lt N` or `lc ...`, else its place among the items (its automatic linetype)
      if (style == 'polygons') then
         t%text = 'fc'
         call push(items, t)
         if (c > 0_I4P) then
            if (tokens(c)%text == 'lt' .or. keyword(tokens(c)%text, 'linetype', 5_I4P)) then
               t%text = 'lt'
               call push(items, t)
               call push(items, tokens(c + 1_I4P))
            else
               do j = c + 1_I4P, min(c + 2_I4P, last)
                  call push(items, tokens(j))
                  if (j == c + 1_I4P .and. .not. is_word(tokens(j)%text, 'rgb rgbcolor')) exit
               enddo
            endif
         else
            t%text = 'lt'
            call push(items, t)
            nf = 1_I4P
            do j = 1_I4P, first - 1_I4P
               if (tokens(j)%kind == TOKEN_COMMA) nf = nf + 1_I4P
            enddo
            t%text = int_str(int(nf, I8P))
            call push(items, t)
         endif
      endif
      ! the grid's corners, autoscaling the axes (no linetype used up)
      self%binary_count = self%binary_count + 1_I4P
      name = '$__voxel'//int_str(int(self%binary_count, I8P))
      write(cell, '(3(ES24.16E3,1X))') self%vgrids(g)%lo
      rows = trim(cell)//new_line('a')
      write(cell, '(3(ES24.16E3,1X))') self%vgrids(g)%hi
      rows = rows//trim(cell)//new_line('a')
      call self%symbols%set_string(name, rows)
      t%kind = TOKEN_COMMA
      t%text = ','
      call push(items, t)
      t%kind = TOKEN_WORD
      do c = 1_I4P, 9_I4P
         select case (c)
         case (1_I4P)
            t%text = name
         case (2_I4P)
            t%text = 'using'
         case (3_I4P)
            t%text = '1:2:3'
         case (4_I4P)
            t%text = 'with'
         case (5_I4P)
            t%text = 'points'
         case (6_I4P)
            t%text = 'ps'
         case (7_I4P)
            t%text = '0'
         case (8_I4P)
            t%text = 'notitle'
         case default
            t%text = '__uncounted'
         endselect
         call push(items, t)
      enddo
      if (last < size(tokens, kind=I4P)) call push(items, tokens(last + 1_I4P))
      k = last + 2_I4P
   enddo
   endsubroutine voxel_items

endmodule foresight_script_annotations
