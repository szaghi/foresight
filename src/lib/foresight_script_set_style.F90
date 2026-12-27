!< foresight_script_set_style, `set` options for key, style, palette, terminal, 3D, fit, table and `unset`.
module foresight_script_set_style
!< foresight_script_set_style, `set` options for key, style, palette, terminal, 3D, fit, table and `unset`.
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
public :: set_style_command
public :: script_unset_command

contains
   recursive subroutine set_style_command(self, tokens, option, iostat, iomsg)
   !< `set` options for key, style, palette, terminal, multiplot, 3D/pm3d/contour, fit, table and datafile.
   class(script_state),           intent(inout) :: self      !< Interpreter.
   type(token_object),            intent(in)    :: tokens(:) !< Option tokens.
   character(len=*),              intent(in)    :: option    !< Option word.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   character(len=:), allocatable                :: text      !< String argument.
   integer(I4P)                                 :: i         !< Token counter.
   integer(I4P)                                 :: k         !< Margin counter.
   integer(I4P)                                 :: width     !< Terminal width.
   integer(I4P)                                 :: height    !< Terminal height.
   integer(I4P)                                 :: seconds   !< Refresh period.
   logical                                      :: pdf_term  !< `set terminal pdfcairo`: its size and font units.
   real(R8P)                                    :: pdf_fontscale !< Its fontscale.
   real(R8P)                                    :: pdf_font_pt   !< Its font size [pt], 0 for none given.
   character(len=48)                            :: pdf_family    !< Its font family, blank for none given.
   logical                                      :: tex_term      !< `set terminal cairolatex`.
   real(R8P)                                    :: pdf_scale0    !< The terminal's default fontscale.
   real(R8P)                                    :: pdf_pt0       !< The terminal's default font size [pt].
   integer(I4P)                                 :: rows      !< Multiplot rows.
   integer(I4P)                                 :: cols      !< Multiplot columns.
   logical                                      :: columns_first !< Multiplot `columnsfirst`.
   logical                                      :: upwards   !< Multiplot `upwards`.
   integer(I4P)                                 :: last      !< Last token of an expression.
   real(R8P)                                    :: margins(4) !< Multiplot layout margins.
   real(R8P)                                    :: spacing(2) !< Multiplot layout spacing.
   logical                                      :: margin_chars(4) !< Those margins in characters.
   logical                                      :: spacing_chars(2) !< That spacing in characters.
   logical                                      :: unit_chars !< The last unit given is characters.
   logical                                      :: set_margins !< Multiplot margins given.
   logical                                      :: set_spacing !< Multiplot spacing given.


   iostat = 0_I4P
   iomsg = ''
   if (keyword(option, 'label', 3_I4P) .or. keyword(option, 'arrow', 3_I4P) .or. keyword(option, 'object', 3_I4P) &
           .or. option == 'pixmap') then
      call annotation_option(self, tokens, iostat, iomsg)
   elseif (keyword(option, 'timestamp', 5_I4P)) then
      call timestamp_option
   elseif (keyword(option, 'jitter', 3_I4P)) then
      call jitter_option
   elseif (keyword(option, 'parametric', 3_I4P)) then
      ! gnuplot `set parametric`: function items in pairs, x(t), y(t) over trange
      if (.not. no_more(tokens, 2_I4P, iostat, iomsg)) return
      self%parametric = .true.
   elseif (keyword(option, 'linetype', 5_I4P)) then
      call linetype_option
   elseif (keyword(option, 'pointsize', 3_I4P)) then
      ! gnuplot `set pointsize S`: the default point size, 1 when bare
      block
         real(R8P) :: v !< Size.

         v = 1.0_R8P
         if (size(tokens) > 1) then
            i = 1_I4P
            if (.not. next_real(tokens, i, v, iostat, iomsg, self%symbols, host=self)) then
               iomsg = 'set pointsize: '//iomsg
               return
            endif
            if (i < size(tokens, kind=I4P)) then
               call fail('set pointsize: unexpected "'//tokens(i + 1_I4P)%text//'"', iostat, iomsg)
               return
            endif
         endif
         if (.not. v > 0.0_R8P) then
            call fail('set pointsize: the size must be positive', iostat, iomsg)
            return
         endif
         self%figure%panels(self%figure%current)%point_scale = v
      endblock
   elseif (option == 'chi_shape') then
      ! gnuplot `set chi_shape fraction F`: the default characteristic length of concave hulls, F times the longest
      ! edge of the convex hull
      block
         real(R8P) :: v !< Fraction.

         if (size(tokens) /= 3) then
            call fail('set chi_shape: fraction F expected', iostat, iomsg)
            return
         endif
         if (.not. keyword(tokens(2)%text, 'fraction', 2_I4P)) then
            call fail('set chi_shape: fraction F expected', iostat, iomsg)
            return
         endif
         if (.not. to_number(tokens(3)%text, v)) then
            call fail('set chi_shape fraction: a number between 0 and 1 expected', iostat, iomsg)
            return
         endif
         if (.not. (v > 0.0_R8P .and. v <= 1.0_R8P)) then
            call fail('set chi_shape fraction: a number between 0 and 1 expected', iostat, iomsg)
            return
         endif
         self%chi_fraction = v
      endblock
   elseif (option == 'rgbmax') then
      block
         real(R8P) :: v !< Full intensity.

         if (size(tokens) /= 2) then
            call fail('set rgbmax: a positive number expected', iostat, iomsg)
            return
         endif
         if (.not. to_number(tokens(2)%text, v)) then
            call fail('set rgbmax: a positive number expected', iostat, iomsg)
            return
         endif
         if (.not. v > 0.0_R8P) then
            call fail('set rgbmax: a positive number expected', iostat, iomsg)
            return
         endif
         self%rgbmax = v
      endblock
   elseif (keyword(option, 'key', 1_I4P)) then
      call key_option
   elseif (option == 'readout') then
      call readout_option
   elseif (keyword(option, 'palette', 3_I4P)) then
      call palette_option
   elseif (option == 'colormap') then
      call colormap_option
   elseif (keyword(option, 'colorsequence', 6_I4P)) then
      call colorsequence_option
   elseif (keyword(option, 'colorbox', 4_I4P)) then
      call colorbox_option
   elseif (keyword(option, 'boxwidth', 3_I4P)) then
      call boxwidth_option
   elseif (keyword(option, 'output', 2_I4P)) then
      if (size(tokens) < 2) then
         ! bare (gnuplot: the standard output): back to the default output
         if (allocated(self%default_output)) self%output = self%default_output
         self%output_set = .false.
         return
      endif
      if (.not. string_argument(self, tokens, text, iostat, iomsg)) return
      if (len(text) == 0) then
         call fail('set output: a file name is required', iostat, iomsg)
         return
      endif
      self%output = text
      self%output_set = .true.
   elseif (keyword(option, 'encoding', 3_I4P)) then
      ! gnuplot's encodings foresight writes faithfully: default (bytes as they are), utf8 (locale, here) and iso_8859_1
      text = 'default'
      if (size(tokens) >= 2) then
         if (tokens(2)%kind == TOKEN_WORD .and. is_word(tokens(2)%text, 'default utf8 locale')) then
            text = tokens(2)%text
         elseif (tokens(2)%kind == TOKEN_WORD .and. size(tokens) == 2 .and. &
                 .not. string_variable_of(self%symbols, tokens(2)%text)) then
            ! an encoding name (iso_8859_1, cp1252, ...), not a variable holding one
            text = tokens(2)%text
         else
            i = 2_I4P
            if (.not. string_expression(self, tokens, i, text, iostat, iomsg)) then
               iomsg = 'set encoding: '//iomsg
               return
            endif
         endif
      endif
      if (text == 'locale') text = 'utf8'
      if (.not. is_word(text, 'default utf8 iso_8859_1')) then
         call fail('set encoding: only default, utf8, locale and iso_8859_1 are supported (the output is UTF-8), not "'// &
                   text//'"', iostat, iomsg)
         return
      endif
      ! ISO 8859-1: its texts written in UTF-8 (gnuplot declares the encoding of its output instead)
      self%figure%latin1 = text == 'iso_8859_1'
      if (text == 'utf8' .and. (self%minus_sign .or. self%micro)) then
         call fail('set encoding utf8: set minussign and set micro are not supported with it (unset them first)', &
                   iostat, iomsg)
         return
      endif
      self%encoding = text
      call self%symbols%set_string('GPVAL_ENCODING', text)
   elseif (keyword(option, 'terminal', 2_I4P)) then
      if (size(tokens) < 2) then
         call fail('set terminal: svg, png, html, pdfcairo, cairolatex, dumb or block expected', iostat, iomsg)
         return
      endif
      text = tokens(2)%text
      ! gnuplot's terminal stack: foresight keeps its one terminal (a script pushes before a printing terminal and pops
      ! after it)
      if (text == 'push' .or. text == 'pop') then
         if (.not. no_more(tokens, 3_I4P, iostat, iomsg)) return
         return
      endif
      tex_term = text == 'cairolatex'
      pdf_term = text == 'pdf' .or. text == 'pdfcairo' .or. tex_term
      pdf_scale0 = merge(0.6_R8P, 0.5_R8P, tex_term)
      pdf_pt0 = merge(11.0_R8P, 12.0_R8P, tex_term)
      pdf_fontscale = pdf_scale0
      pdf_font_pt = 0.0_R8P
      pdf_family = ''
      select case (text)
      case ('svg', 'html', 'png', 'pngcairo')
         if (text == 'pngcairo') text = 'png'
      case ('cairolatex')
         ! gnuplot 6.0's cairolatex: pdfcairo's drawing (5 x 3 inches, 0.5 pt lines), its texts set by LaTeX, laid out
         ! for 11 pt at fontscale 0.6 (drawn at 4/3: 8.8 pt), black (blacktext), for \input
         call self%figure%set_page_size(5.0_R8P, 3.0_R8P, 'in')
         call self%figure%set_font(',11', 0.6_R8P * 4.0_R8P / 3.0_R8P)
         call self%figure%set_pdf(linewidth=0.5_R8P / 0.75_R8P, dashlength=1.0_R8P, cap='butt', mono=.false.)
         call self%figure%set_cairolatex(standalone=.false., colortext=.false., header='', font='', size=11.0_R8P)
      case ('pdf', 'pdfcairo')
         ! gnuplot 6.0's pdfcairo: 5 x 3 inches, "Sans,12" at fontscale 0.5 (drawn at 4/3 of its points, pango's 96 dpi:
         ! 8 pt), lines of 0.5 pt, butt caps, color
         text = 'pdfcairo'
         call self%figure%set_page_size(5.0_R8P, 3.0_R8P, 'in')
         call self%figure%set_font(',12', 0.5_R8P * 4.0_R8P / 3.0_R8P)
         call self%figure%set_pdf(linewidth=0.5_R8P / 0.75_R8P, dashlength=1.0_R8P, cap='butt', mono=.false.)
      case ('dumb', 'block')
         ! gnuplot dumb and block default size, in characters
         self%figure%width = 79.0_R8P * DUMB_CELL(1) * self%figure%font_size
         self%figure%height = 24.0_R8P * DUMB_CELL(2) * self%figure%font_size
         call self%figure%set_text(charset=merge('dumb     ', 'quadrants', text == 'dumb'), colors='mono')
      case ('unknown')
         ! gnuplot's terminal that draws nothing: a plot run for its ranges (GPVAL_X_MIN...) alone
      case default
         call fail('set terminal: unsupported terminal "'//text//'" (supported: svg, png, html, pdfcairo, pdf, cairolatex, '// &
                   'dumb, block, unknown)', iostat, iomsg)
         return
      endselect
      self%term_name = text
      call self%symbols%set_string('GPVAL_TERM', text)
      i = 3_I4P
      do while (i <= size(tokens, kind=I4P))
         if (tex_term .and. is_word(tokens(i)%text, 'enhanced noenhanced')) then
            call fail('set terminal cairolatex: extraneous argument "'//tokens(i)%text//'" (LaTeX sets the texts)', &
                      iostat, iomsg)
            return
         elseif (is_word(tokens(i)%text, 'enhanced noenhanced')) then
            call self%figure%set_enhanced(tokens(i)%text == 'enhanced')
         elseif (tex_term .and. tokens(i)%text == 'pdf') then
            continue
         elseif (tex_term .and. is_word(tokens(i)%text, 'eps png')) then
            call fail('set terminal cairolatex: '//tokens(i)%text//' is not supported (the graphics are pdf)', iostat, &
                      iomsg)
            return
         elseif (tex_term .and. (keyword(tokens(i)%text, 'standalone', 5_I4P) .or. &
                                 keyword(tokens(i)%text, 'input', 3_I4P))) then
            call self%figure%set_cairolatex(standalone=tokens(i)%text(1:1) == 's')
         elseif (tex_term .and. (keyword(tokens(i)%text, 'blacktext', 1_I4P) .or. &
                                 keyword(tokens(i)%text, 'colortext', 6_I4P) .or. &
                                 keyword(tokens(i)%text, 'colourtext', 7_I4P))) then
            call self%figure%set_cairolatex(colortext=tokens(i)%text(1:1) == 'c')
         elseif (tex_term .and. tokens(i)%text == 'noheader') then
            call self%figure%set_cairolatex(header='')
         elseif (tex_term .and. tokens(i)%text == 'header') then
            block
               character(len=:), allocatable :: code !< LaTeX code.

               i = i + 1_I4P
               if (.not. string_expression(self, tokens, i, code, iostat, iomsg)) then
                  iomsg = 'set terminal: header: '//iomsg
                  return
               endif
               call self%figure%set_cairolatex(header=code)
            endblock
         elseif ((text == 'dumb' .or. text == 'block') .and. is_word(tokens(i)%text, 'mono ansi ansi256 ansirgb')) then
            call self%figure%set_text(colors=tokens(i)%text)
         elseif (text == 'block' .and. is_word(tokens(i)%text, 'half quadrants sextants braille')) then
            call self%figure%set_text(charset=tokens(i)%text)
         elseif (text == 'html' .and. is_word(tokens(i)%text, 'caption nocaption')) then
            ! foresight: the caption (`set caption`) under the plot of the html page, its Markdown rendered
            call self%figure%set_html_caption(tokens(i)%text == 'caption')
         elseif ((text == 'svg' .or. text == 'html') .and. is_word(tokens(i)%text, 'fontglyphs fontnames')) then
            ! the SVG files' texts from the glyphs or by name (the HTML pages keep theirs by name)
            call self%figure%set_fontglyphs(svg=tokens(i)%text == 'fontglyphs')
         elseif (pdf_term .and. keyword(tokens(i)%text, 'size', 2_I4P)) then
            ! lengths with their units (inches by default), or a paper's column: single 8.5 x 6 cm, double 17.8 x 8 cm
            if (i < size(tokens, kind=I4P)) then
               if (tokens(i + 1_I4P)%text == 'single' .or. tokens(i + 1_I4P)%text == 'double') then
                  i = i + 1_I4P
                  if (tokens(i)%text == 'single') then
                     call self%figure%set_page_size(8.5_R8P, 6.0_R8P, 'cm')
                  else
                     call self%figure%set_page_size(17.8_R8P, 8.0_R8P, 'cm')
                  endif
                  i = i + 1_I4P
                  cycle
               endif
            endif
            block
               real(R8P) :: lengths(2) !< Width and height [px].

               if (.not. next_length(tokens, i, lengths(1), iostat, iomsg)) return
               i = i + 1_I4P
               if (i > size(tokens, kind=I4P)) then
                  call fail('set terminal: size W,H expected', iostat, iomsg)
                  return
               endif
               if (tokens(i)%kind /= TOKEN_COMMA) then
                  call fail('set terminal: size W,H expected', iostat, iomsg)
                  return
               endif
               if (.not. next_length(tokens, i, lengths(2), iostat, iomsg)) return
               if (.not. all(lengths > 0.0_R8P)) then
                  call fail('set terminal: size must be positive', iostat, iomsg)
                  return
               endif
               call self%figure%set_page_size(lengths(1), lengths(2), 'px')
            endblock
         elseif (pdf_term .and. keyword(tokens(i)%text, 'fontscale', 5_I4P)) then
            if (.not. next_real(tokens, i, pdf_fontscale, iostat, iomsg)) return
         elseif (pdf_term .and. (keyword(tokens(i)%text, 'linewidth', 5_I4P) .or. tokens(i)%text == 'lw')) then
            block
               real(R8P) :: lw !< Line width factor.

               if (.not. next_real(tokens, i, lw, iostat, iomsg)) return
               ! on gnuplot's 0.5 pt lines (foresight's are 0.75 pt)
               call self%figure%set_pdf(linewidth=lw * 0.5_R8P / 0.75_R8P)
            endblock
         elseif (pdf_term .and. (keyword(tokens(i)%text, 'dashlength', 5_I4P) .or. tokens(i)%text == 'dl')) then
            block
               real(R8P) :: dl !< Dash length factor.

               if (.not. next_real(tokens, i, dl, iostat, iomsg)) return
               call self%figure%set_pdf(dashlength=dl)
            endblock
         elseif (pdf_term .and. is_word(tokens(i)%text, 'rounded butt square')) then
            call self%figure%set_pdf(cap=tokens(i)%text)
         elseif (pdf_term .and. is_word(tokens(i)%text, 'mono monochrome color colour')) then
            call self%figure%set_pdf(mono=tokens(i)%text(1:2) == 'mo')
         elseif (pdf_term .and. keyword(tokens(i)%text, 'background', 4_I4P)) then
            block
               character(len=:), allocatable :: spec  !< Color spec.
               character(len=:), allocatable :: color !< SVG color.
               logical                       :: ok    !< A color.

               i = i + 1_I4P
               if (.not. string_expression(self, tokens, i, spec, iostat, iomsg)) then
                  iomsg = 'set terminal: background: '//iomsg
                  return
               endif
               call gnuplot_color(spec, color, ok)
               if (.not. ok) then
                  call fail('set terminal: background: not a color: "'//spec//'"', iostat, iomsg)
                  return
               endif
               call self%figure%set_pdf(background=color)
            endblock
         elseif (pdf_term .and. tokens(i)%text == 'transparent') then
            ! gnuplot's default: the page color stays the figure's
            continue
         elseif (pdf_term .and. is_word(tokens(i)%text, 'fontglyphs fontnames')) then
            call self%figure%set_fontglyphs(pdf=tokens(i)%text == 'fontglyphs')
         elseif (pdf_term .and. is_word(tokens(i)%text, 'compress nocompress')) then
            ! foresight: the PDF's page, tiles and fonts compressed too (its images always are)
            call self%figure%set_compression(streams=tokens(i)%text == 'compress')
         elseif ((pdf_term .or. text == 'svg' .or. text == 'png' .or. text == 'html') .and. tokens(i)%text == 'deflate') then
            ! foresight: the compression effort, fast (the default) or best
            if (i == size(tokens, kind=I4P)) then
               call fail('set terminal: deflate fast or best expected', iostat, iomsg)
               return
            endif
            i = i + 1_I4P
            if (.not. is_word(tokens(i)%text, 'fast best')) then
               call fail('set terminal: deflate fast or best, not "'//tokens(i)%text//'"', iostat, iomsg)
               return
            endif
            call self%figure%set_compression(effort=tokens(i)%text)
         elseif (keyword(tokens(i)%text, 'size', 2_I4P)) then
            if (.not. next_integer(tokens, i, width, iostat, iomsg)) return
            i = i + 1_I4P
            if (i > size(tokens, kind=I4P)) then
               call fail('set terminal: size W,H expected', iostat, iomsg)
               return
            endif
            if (tokens(i)%kind /= TOKEN_COMMA) then
               call fail('set terminal: size W,H expected', iostat, iomsg)
               return
            endif
            if (.not. next_integer(tokens, i, height, iostat, iomsg)) return
            if (width < 1_I4P .or. height < 1_I4P) then
               call fail('set terminal: size must be positive', iostat, iomsg)
               return
            endif
            if (text == 'dumb' .or. text == 'block') then
               ! characters to the virtual pixels of the text devices
               self%figure%width = real(width, R8P) * DUMB_CELL(1) * self%figure%font_size
               self%figure%height = real(height, R8P) * DUMB_CELL(2) * self%figure%font_size
            else
               self%figure%width = real(width, R8P)
               self%figure%height = real(height, R8P)
            endif
         elseif (keyword(tokens(i)%text, 'refresh', 3_I4P)) then
            if (.not. next_integer(tokens, i, seconds, iostat, iomsg)) return
            call self%figure%set_refresh(seconds)
         elseif (tokens(i)%text == 'theme') then
            i = i + 1_I4P
            if (i > size(tokens, kind=I4P)) then
               call fail('set terminal: theme needs a name ('//THEMES//')', iostat, iomsg)
               return
            endif
            if (.not. is_word(tokens(i)%text, THEMES)) then
               call fail('set terminal: unknown theme "'//tokens(i)%text//'" (supported: '//THEMES//')', iostat, iomsg)
               return
            endif
            ! `theme paper serif`: its texts in Latin Modern Roman
            if (tokens(i)%text == 'paper' .and. i < size(tokens, kind=I4P)) then
               if (tokens(i + 1_I4P)%text == 'serif') then
                  call self%figure%set_theme(name='paper', serif=.true.)
                  i = i + 2_I4P
                  cycle
               endif
            endif
            call self%figure%set_theme(name=tokens(i)%text)
         elseif (tokens(i)%text == 'glow' .or. tokens(i)%text == 'noglow') then
            call self%figure%set_theme(glow=tokens(i)%text == 'glow')
         elseif (tex_term .and. tokens(i)%text == 'font') then
            block
               character(len=:), allocatable :: spec  !< Font string.
               real(R8P)                     :: size  !< Size [pt].
               integer(I4P)                  :: comma !< Its comma.
               integer(I4P)                  :: ios   !< Read status.

               ! "name,size" as gnuplot's cairo terminals read it: the name a LaTeX font name, the size if a number
               i = i + 1_I4P
               if (.not. string_expression(self, tokens, i, spec, iostat, iomsg)) then
                  iomsg = 'set terminal: font: '//iomsg
                  return
               endif
               comma = index(spec, ',')
               if (comma > 0) then
                  read(spec(comma + 1:), *, iostat=ios) size
                  if (ios == 0 .and. size > 0.0_R8P) then
                     pdf_font_pt = size
                     call self%figure%set_cairolatex(size=size)
                  endif
                  spec = spec(:comma - 1)
               endif
               call self%figure%set_cairolatex(font=trim(spec))
            endblock
         elseif (tokens(i)%text == 'font') then
            block
               type(font_object) :: font !< Page font.

               if (.not. font_spec(self, tokens, i, font, iostat, iomsg, terminal=.true.)) then
                  iomsg = 'set terminal: '//iomsg
                  return
               endif
               ! the size and family of every text (gnuplot's terminal font); pdfcairo's in points, with fontscale
               if (pdf_term) then
                  pdf_font_pt = font%size
                  pdf_family = font%family
               else
                  if (font%size > 0.0_R8P) self%figure%font_size = font%size
                  self%figure%font_family = font%family
               endif
            endblock
         else
            call fail('set terminal: unsupported option "'//tokens(i)%text//'"', iostat, iomsg)
            return
         endif
         i = i + 1_I4P
      enddo
      ! the elements' fonts (`set title font ",18"`): points times fontscale and 4/3, as the terminal's, in px
      self%element_scale = merge(pdf_fontscale * 16.0_R8P / 9.0_R8P, 1.0_R8P, pdf_term)
      ! pdfcairo's font: its size in points times fontscale and 4/3 (12 if none given; gnuplot's cairo terminals draw a
      ! font of S points at 4/3 S), its family
      if (pdf_term .and. (pdf_font_pt > 0.0_R8P .or. pdf_fontscale /= pdf_scale0 .or. len_trim(pdf_family) > 0)) then
         if (.not. pdf_font_pt > 0.0_R8P) pdf_font_pt = pdf_pt0
         call self%figure%set_font(trim(pdf_family)//','//fixed(pdf_font_pt, 3_I4P), pdf_fontscale * 4.0_R8P / 3.0_R8P)
      endif
      ! the terminal decides the format of the default output, never of one set explicitly
      if (.not. self%output_set) then
         if (text == 'dumb' .or. text == 'block') then
            self%output = '-'
         elseif (self%output == '-' .and. tex_term) then
            self%output = 'foresight.tex'
         elseif (self%output == '-' .and. pdf_term) then
            self%output = 'foresight.pdf'
         elseif (self%output == '-') then
            self%output = 'foresight.'//text
         elseif (tex_term) then
            self%output = change_extension(self%output, 'tex')
         elseif (pdf_term) then
            self%output = change_extension(self%output, 'pdf')
         else
            self%output = change_extension(self%output, text)
         endif
      endif
   elseif (keyword(option, 'style', 2_I4P)) then
      call style_option
   elseif (keyword(option, 'dummy', 2_I4P)) then
      ! set dummy NAME[, NAME2...]: the first names the variable of the functions (the others are splot's)
      if (size(tokens) < 2) then
         self%dummy = ''
   self%dummies = ''
      elseif (tokens(2)%kind /= TOKEN_WORD .or. &
              verify(tokens(2)%text, UNAME_CHARS) /= 0 .or. &
              scan(tokens(2)%text(1:1), '0123456789') > 0) then
         call fail('set dummy: a variable name is expected, found "'//tokens(2)%text//'"', iostat, iomsg)
         return
      else
         self%dummy = tokens(2)%text
         ! all the names, for a fit of several variables (`set dummy x, y, x2, x3`)
         self%dummies = ''
         do i = 2_I4P, size(tokens, kind=I4P)
            if (tokens(i)%kind == TOKEN_WORD) self%dummies = self%dummies//' '//tokens(i)%text
         enddo
      endif
   elseif (keyword(option, 'termoption', 5_I4P)) then
      ! gnuplot's terminal options foresight honours: dashed lines are always there (dash, dashed), its text is never
      ! enhanced (noenhanced); font is read and ignored
      i = 2_I4P
      do while (i <= size(tokens, kind=I4P))
         select case (tokens(i)%text)
         case ('dash', 'dashed', 'solid')
            ! solid: gnuplot's svg draws the dash types anyway
            continue
         case ('noenhanced', 'noenh')
            call self%figure%set_enhanced(.false.)
         case ('enhanced', 'enh')
            call self%figure%set_enhanced(.true.)
         case ('font')
            block
               type(font_object) :: font !< Page font.

               if (.not. font_spec(self, tokens, i, font, iostat, iomsg, terminal=.true.)) then
                  iomsg = 'set terminal: '//iomsg
                  return
               endif
               ! the size and family of every text (gnuplot's terminal font)
               if (font%size > 0.0_R8P) self%figure%font_size = font%size
               self%figure%font_family = font%family
            endblock
         case default
            call fail('set termoption: unsupported option "'//tokens(i)%text//'" (dash, solid, noenhanced, font)', &
                      iostat, iomsg)
            return
         endselect
         i = i + 1_I4P
      enddo
   elseif (keyword(option, 'datafile', 5_I4P)) then
      ! `columnheaders` (or `nocolumnheaders`) first, the other options after it as their own setting
      if (size(tokens) > 1) then
         if (keyword(tokens(2)%text, 'columnheaders', 7_I4P) .or. keyword(tokens(2)%text, 'nocolumnheaders', 9_I4P)) &
            then
            self%column_headers = tokens(2)%text(1:2) /= 'no'
            if (size(tokens) > 2) call self%set_command([tokens(1), tokens(3:)], iostat, iomsg)
            return
         endif
         ! `markdown` (foresight): files and datablocks read as Markdown tables, whatever their names
         if (tokens(2)%text == 'markdown' .or. tokens(2)%text == 'nomarkdown') then
            self%datafile_markdown = tokens(2)%text == 'markdown'
            if (size(tokens) > 2) call self%set_command([tokens(1), tokens(3:)], iostat, iomsg)
            return
         endif
      endif
      call datafile_option
   elseif (option == 'fit') then
      call fit_option
   elseif (keyword(option, 'print', 2_I4P)) then
      call print_option
   elseif (keyword(option, 'table', 3_I4P)) then
      call table_option
   elseif (keyword(option, 'errorbars', 6_I4P) .or. keyword(option, 'bars', 3_I4P)) then
      call errorbars_option
   elseif (keyword(option, 'samples', 3_I4P)) then
      call samples_option(.true.)
   elseif (keyword(option, 'multiplot', 5_I4P)) then
      rows = 0_I4P
      cols = 0_I4P
      margins = -1.0_R8P
      spacing = 0.05_R8P
      margin_chars = .false.
      spacing_chars = .false.
      set_margins = .false.
      set_spacing = .false.
      text = ''
      columns_first = .false.
      upwards = .false.
      i = 2_I4P
      do while (i <= size(tokens, kind=I4P))
         if (keyword(tokens(i)%text, 'rowsfirst', 3_I4P)) then
            columns_first = .false.
         elseif (keyword(tokens(i)%text, 'columnsfirst', 3_I4P)) then
            columns_first = .true.
         elseif (keyword(tokens(i)%text, 'downwards', 4_I4P)) then
            upwards = .false.
         elseif (keyword(tokens(i)%text, 'upwards', 2_I4P)) then
            upwards = .true.
         elseif (tokens(i)%text == 'font') then
            ! the font of the title
            if (.not. font_spec(self, tokens, i, self%figure%title_font, iostat, iomsg)) then
               iomsg = 'set multiplot: '//iomsg
               return
            endif
         elseif (keyword(tokens(i)%text, 'margins', 3_I4P)) then
            ! `margins [screen|char] L, R, B, T`: the unit of one value is that of the next too
            unit_chars = .false.
            do k = 1_I4P, 4_I4P
               if (k > 1_I4P) then
                  i = i + 1_I4P
                  if (i > size(tokens, kind=I4P)) exit
                  if (tokens(i)%kind /= TOKEN_COMMA) exit
               endif
               if (.not. layout_value(margins(k), unit_chars)) return
               margin_chars(k) = unit_chars
            enddo
            if (k <= 4_I4P) then
               call fail('set multiplot: margins LEFT, RIGHT, BOTTOM, TOP expected', iostat, iomsg)
               return
            endif
            set_margins = .true.
         elseif (keyword(tokens(i)%text, 'spacing', 3_I4P)) then
            ! `spacing [screen|char] X [, [screen|char] Y]`: Y is X when absent
            unit_chars = .false.
            if (.not. layout_value(spacing(1), unit_chars)) return
            spacing_chars = unit_chars
            spacing(2) = spacing(1)
            if (i < size(tokens, kind=I4P)) then
               if (tokens(i + 1_I4P)%kind == TOKEN_COMMA) then
                  i = i + 1_I4P
                  if (.not. layout_value(spacing(2), unit_chars)) return
                  spacing_chars(2) = unit_chars
               endif
            endif
            set_spacing = .true.
         elseif (keyword(tokens(i)%text, 'layout', 3_I4P)) then
            if (.not. next_integer(tokens, i, rows, iostat, iomsg)) return
            i = i + 1_I4P
            if (i > size(tokens, kind=I4P)) then
               call fail('set multiplot: layout ROWS,COLS expected', iostat, iomsg)
               return
            endif
            if (tokens(i)%kind /= TOKEN_COMMA) then
               call fail('set multiplot: layout ROWS,COLS expected', iostat, iomsg)
               return
            endif
            if (.not. next_integer(tokens, i, cols, iostat, iomsg)) return
         elseif (keyword(tokens(i)%text, 'title', 1_I4P)) then
            i = i + 1_I4P
            if (i > size(tokens, kind=I4P)) then
               call fail('set multiplot: title needs a quoted string', iostat, iomsg)
               return
            endif
            if (.not. string_expression(self, tokens, i, text, iostat, iomsg)) then
               iomsg = 'set multiplot: title: '//iomsg
               return
            endif
         else
            call fail('set multiplot: unsupported option "'//tokens(i)%text//'"', iostat, iomsg)
            return
         endif
         i = i + 1_I4P
      enddo
      if (rows == 0_I4P .and. cols == 0_I4P) then
         ! no layout: manual multiplot, each panel in its set origin / set size box
         call self%figure%set_multiplot(title=text)
      else
         if (rows < 1_I4P .or. cols < 1_I4P) then
            call fail('set multiplot: layout ROWS,COLS needs positive values', iostat, iomsg)
            return
         endif
         ! the layout places the panels, a set origin and size kept for after `unset multiplot` (gnuplot's)
         associate(panel => self%figure%panels(self%figure%current))
            self%layout_kept = any(panel%origin /= 0.0_R8P) .or. any(panel%size /= 1.0_R8P)
            if (self%layout_kept) then
               self%kept_origin = panel%origin
               self%kept_size = panel%size
               panel%origin = 0.0_R8P
               panel%size = 1.0_R8P
            endif
         endassociate
         call self%figure%set_multiplot(rows, cols, text)
         self%figure%columns_first = columns_first
         self%figure%upwards = upwards
         ! gnuplot: margins place every plot area, with spacing (0.05 screen without); spacing alone does nothing
         if (set_margins) then
            if (set_spacing .and. (any(margins < 0.0_R8P) .or. any(spacing < 0.0_R8P))) then
               call fail('set multiplot: must give positive margin and spacing values', iostat, iomsg)
               return
            endif
            self%figure%layout_margins = margins
            self%figure%layout_chars = margin_chars
            if (set_spacing) then
               self%figure%layout_spacing = spacing
               self%figure%spacing_chars = spacing_chars
            endif
         endif
      endif
      self%multiplot = .true.
      self%advance_pending = .false.
   elseif (keyword(option, 'isosamples', 3_I4P)) then
      ! the surfaces' (splot, not in foresight); M the v samples of the `'++'` pseudo-file
      call samples_option(.false.)
   elseif (keyword(option, 'pm3d', 2_I4P)) then
      call pm3d_option(tokens)
   elseif (keyword(option, 'contours', 3_I4P)) then
      ! `set contour[s] [base|surface|both]` (gnuplot's cont$ours)
      associate(cnt => self%figure%panels(self%figure%current)%contour)
         cnt%place = 'base'
         if (size(tokens) > 1) then
            if (keyword(tokens(2)%text, 'base', 2_I4P)) then
               cnt%place = 'base'
            elseif (keyword(tokens(2)%text, 'surface', 1_I4P)) then
               cnt%place = 'surface'
            elseif (keyword(tokens(2)%text, 'both', 2_I4P)) then
               cnt%place = 'both'
            else
               call fail('set contour: base, surface or both expected, found "'//tokens(2)%text//'"', iostat, iomsg)
               return
            endif
            if (.not. no_more(tokens, 3_I4P, iostat, iomsg)) return
         endif
         cnt%on = .true.
      endassociate
   elseif (keyword(option, 'walls', 4_I4P)) then
      call wall_option(self, tokens, iostat, iomsg)
   elseif (option == 'boxdepth') then
      ! gnuplot's set_boxdepth: the depth of splot's boxes, `square` as wide as deep on the page, none bare
      associate(panel => self%figure%panels(self%figure%current))
         panel%boxdepth = 0.0_R8P
         if (size(tokens) >= 2) then
            if (tokens(2)%text == 'square') then
               panel%boxdepth = -1.0_R8P
               if (.not. no_more(tokens, 3_I4P, iostat, iomsg)) return
            else
               block
                  integer(I4P) :: i !< Token.
                  real(R8P)    :: v !< Depth.

                  i = 1_I4P
                  if (.not. next_real(tokens, i, v, iostat, iomsg, self%symbols, host=self)) return
                  panel%boxdepth = v
                  if (.not. no_more(tokens, i + 1_I4P, iostat, iomsg)) return
               endblock
            endif
         endif
      endassociate
   elseif (option == 'contourfill') then
      ! gnuplot's set_contourfill: the slices of `with contourfill`, one option per command
      cfill_set: block
      integer(I4P) :: i !< Token.
      integer(I4P) :: n !< Number read.

      associate(panel => self%figure%panels(self%figure%current))
         if (size(tokens) < 2) then
            call fail('set contourfill: auto N, ztics, cbtics, palette or firstlinetype N expected', iostat, iomsg)
            return
         endif
         i = 2_I4P
         if (tokens(2)%text == 'auto') then
            if (.not. next_integer(tokens, i, n, iostat, iomsg, self%symbols, host=self)) return
            panel%cfill_mode = 0_I4P
            panel%cfill_n = max(1_I4P, min(n, 100_I4P))
         elseif (tokens(2)%text == 'ztics') then
            panel%cfill_mode = 1_I4P
         elseif (tokens(2)%text == 'cbtics') then
            panel%cfill_mode = 2_I4P
         elseif (keyword(tokens(2)%text, 'palette', 3_I4P)) then
            panel%cfill_lt = -1_I4P
         elseif (keyword(tokens(2)%text, 'firstlinetype', 5_I4P)) then
            if (.not. next_integer(tokens, i, n, iostat, iomsg, self%symbols, host=self)) return
            panel%cfill_lt = n
         else
            call fail('set contourfill: unrecognized option "'//tokens(2)%text//'"', iostat, iomsg)
            return
         endif
         if (.not. no_more(tokens, i + 1_I4P, iostat, iomsg)) return
      endassociate
      endblock cfill_set
   elseif (keyword(option, 'cntrparam', 5_I4P)) then
      call cntrparam_option(tokens)
   elseif (keyword(option, 'dgrid3d', 2_I4P)) then
      call dgrid3d_option(tokens)
   elseif (keyword(option, 'cntrlabel', 5_I4P)) then
      call cntrlabel_option(tokens)
   elseif (option == 'clabel') then
      ! gnuplot's deprecated `set clabel ["format"]`: the levels in their own linetypes, the format theirs
      self%figure%panels(self%figure%current)%contour%onecolor = .false.
      if (size(tokens) > 1) then
         i = 2_I4P
         if (.not. string_expression(self, tokens, i, text, iostat, iomsg)) then
            iomsg = 'set clabel: '//iomsg
            return
         endif
         self%figure%panels(self%figure%current)%contour%format = text
      endif
   elseif (keyword(option, 'view', 2_I4P)) then
      ! gnuplot's vi$ew
      call view_option(tokens)
   elseif (keyword(option, 'xyplane', 3_I4P) .or. keyword(option, 'ticslevel', 5_I4P)) then
      call xyplane_option(tokens)
   elseif (keyword(option, 'surface', 2_I4P)) then
      ! `set surface [implicit|explicit]`: the surfaces drawn (the pm3d modes read)
      if (size(tokens) > 1) then
         if (.not. is_word(tokens(2)%text, 'implicit explicit')) then
            call fail('set surface: implicit or explicit expected, found "'//tokens(2)%text//'"', iostat, iomsg)
            return
         endif
         if (.not. no_more(tokens, 3_I4P, iostat, iomsg)) return
      endif
      self%figure%panels(self%figure%current)%view3d%surface = .true.
   elseif (keyword(option, 'mouse', 3_I4P)) then
      ! interactive terminals only: the options are not read
      continue
   elseif (keyword(option, 'macros', 3_I4P)) then
      ! macros are always on, as gnuplot 6.0's (the command is kept for old scripts)
      if (.not. no_more(tokens, 2_I4P, iostat, iomsg)) return
   elseif (option == 'pointintervalbox') then
      ! the blank around the points of `pointinterval` lines, not drawn by foresight: checked and ignored
      block
         real(R8P) :: v !< Box size.

         i = 2_I4P
         if (i > size(tokens, kind=I4P)) return
         last = expression_end(tokens, i)
         call self%symbols%constant(expression_source(tokens(i:last)), v, iostat, iomsg, &
                                    degrees=self%figure%panels(self%figure%current)%degrees, host=self)
         if (iostat /= 0_I4P) then
            iomsg = 'set pointintervalbox: '//iomsg
            return
         endif
         if (.not. no_more(tokens, last + 1_I4P, iostat, iomsg)) return
      endblock
   elseif (keyword(option, 'minussign', 5_I4P) .or. keyword(option, 'minus_sign', 5_I4P) .or. &
           keyword(option, 'micro', 3_I4P)) then
      ! gnuplot's minus sign (U+2212) and micro sign: only for an encoding that has them, not the default one
      if (self%encoding == 'utf8') then
         call fail('set '//option//': not supported with set encoding utf8 (the default encoding has no such sign)', &
                   iostat, iomsg)
         return
      endif
      if (keyword(option, 'micro', 3_I4P)) then
         ! `set micro "string"`: the sign to use, read
         if (size(tokens) > 1) then
            i = 2_I4P
            if (.not. string_expression(self, tokens, i, text, iostat, iomsg)) then
               iomsg = 'set micro: '//iomsg
               return
            endif
            if (.not. no_more(tokens, i + 1_I4P, iostat, iomsg)) return
         endif
         self%micro = .true.
      else
         if (.not. no_more(tokens, 2_I4P, iostat, iomsg)) return
         self%minus_sign = .true.
      endif
   elseif (keyword(option, 'overflow', 3_I4P)) then
      ! integer overflow of + - * **: float (default), undefined or NaN (gnuplot 6.0)
      if (size(tokens) == 1) then
         self%overflow_mode = OVERFLOW_FLOAT
      elseif (tokens(2)%text == 'float') then
         self%overflow_mode = OVERFLOW_FLOAT
      elseif (tokens(2)%text == 'undefined') then
         self%overflow_mode = OVERFLOW_UNDEFINED
      elseif (tokens(2)%text == 'NaN' .or. tokens(2)%text == 'nan') then
         self%overflow_mode = OVERFLOW_NAN
      else
         call fail('set overflow: float, undefined or NaN expected, found "'//tokens(2)%text//'"', iostat, iomsg)
         return
      endif
      if (size(tokens) > 2) then
         if (.not. no_more(tokens, 3_I4P, iostat, iomsg)) return
      endif
   elseif (option == 'cornerpoles') then
      ! gnuplot 6.0's set cornerpoles (the default): the verticals from the base plane to the surface's corners
      if (.not. no_more(tokens, 2_I4P, iostat, iomsg)) return
      self%figure%panels(self%figure%current)%view3d%cornerpoles = .true.
   elseif (keyword(option, 'hidden3d', 3_I4P)) then
      ! gnuplot's set hidden3d: the surfaces opaque (a painter's algorithm here), the underside in the linetype offset
      ! after the surface's own; the other options read
      associate(view => self%figure%panels(self%figure%current)%view3d)
         view%hidden3d = .true.
         i = 1_I4P
         do while (i < size(tokens, kind=I4P))
            i = i + 1_I4P
            select case (tokens(i)%text)
            case ('defaults')
               view%hidden_offset = 1_I4P
            case ('offset')
               if (.not. next_integer(tokens, i, k, iostat, iomsg, self%symbols, host=self)) return
               view%hidden_offset = k
            case ('nooffset')
               view%hidden_offset = 0_I4P
            case ('trianglepattern', 'undefined')
               if (.not. next_integer(tokens, i, k, iostat, iomsg, self%symbols, host=self)) return
            case ('noundefined', 'altdiagonal', 'noaltdiagonal', 'bentover', 'nobentover', 'front', 'back')
               continue
            case default
               call fail('set hidden3d: unsupported option "'//tokens(i)%text//'" (defaults, offset N, nooffset, '// &
                         'trianglepattern N, undefined N, noundefined, [no]altdiagonal, [no]bentover, front, back)', &
                         iostat, iomsg)
               return
            endselect
         enddo
      endassociate
   elseif (keyword(option, 'mapping', 3_I4P)) then
      ! gnuplot's set mapping: the columns of splot's data, x:y:z, theta:phi:r or theta:z:r
      if (size(tokens) < 2) then
         self%mapping = 0_I4P
      elseif (keyword(tokens(2)%text, 'cartesian', 2_I4P)) then
         self%mapping = 0_I4P
      elseif (keyword(tokens(2)%text, 'spherical', 1_I4P)) then
         self%mapping = 1_I4P
      elseif (keyword(tokens(2)%text, 'cylindrical', 2_I4P)) then
         self%mapping = 2_I4P
      else
         call fail('set mapping: cartesian, spherical or cylindrical expected, found "'//tokens(2)%text//'"', &
                   iostat, iomsg)
         return
      endif
      if (size(tokens) > 2) then
         if (.not. no_more(tokens, 3_I4P, iostat, iomsg)) return
      endif
   else
      call fail('unsupported option "set '//option//'"', iostat, iomsg)
   endif
   contains
      function layout_value(v, chars) result(ok)
      !< A multiplot margin or spacing after token `i` (left on its last token): `[screen|char[acter]] EXPR`, the unit
      !< kept from the previous value when absent (`chars`); negative is none (-1), a screen fraction clamped to [0,1].
      real(R8P), intent(out)   :: v     !< Value.
      logical,   intent(inout) :: chars !< In characters, else screen.
      logical                  :: ok    !< Read.

      v = -1.0_R8P
      ok = .false.
      i = i + 1_I4P
      if (i > size(tokens, kind=I4P)) then
         call fail('set multiplot: a margin or spacing value is expected', iostat, iomsg)
         return
      endif
      if (keyword(tokens(i)%text, 'screen', 2_I4P)) then
         chars = .false.
         i = i + 1_I4P
      elseif (keyword(tokens(i)%text, 'character', 4_I4P)) then
         chars = .true.
         i = i + 1_I4P
      endif
      if (i > size(tokens, kind=I4P)) then
         call fail('set multiplot: a margin or spacing value is expected', iostat, iomsg)
         return
      endif
      last = expression_end(tokens, i)
      call self%symbols%constant(expression_source(tokens(i:last)), v, iostat, iomsg, &
                                 degrees=self%figure%panels(self%figure%current)%degrees, host=self)
      if (iostat /= 0_I4P) then
         iomsg = 'set multiplot: '//iomsg
         return
      endif
      i = last
      if (v < 0.0_R8P) v = -1.0_R8P
      if (.not. chars .and. v >= 0.0_R8P) v = min(v, 1.0_R8P)
      ok = .true.
      endfunction layout_value

      subroutine print_option
      !< `set print ["file" [append] | "-" | $NAME [append]]`: where `print` writes; a file or a datablock is emptied
      !< unless `append`; bare, the standard error.
      character(len=:), allocatable :: name   !< File name.
      integer(I4P)                  :: unit   !< File unit.
      integer(I4P)                  :: k      !< Last token of the name.
      logical                       :: append !< `append` given.
      character(len=:), allocatable :: text   !< Datablock lines.
      logical                       :: found  !< Datablock defined.

      if (size(tokens) == 1) then
         self%print_file = ''
         return
      endif
      k = 2_I4P
      if (tokens(2)%kind == TOKEN_WORD .and. is_datablock(tokens(2)%text)) then
         ! a datablock, its lines the printed ones
         name = tokens(2)%text
      elseif (tokens(2)%kind == TOKEN_STRING .or. tokens(2)%kind == TOKEN_WORD) then
         if (.not. keyword(tokens(2)%text, 'append', 3_I4P) .or. tokens(2)%kind == TOKEN_STRING) then
            if (.not. string_expression(self, tokens, k, name, iostat, iomsg)) then
               iomsg = 'set print: '//iomsg
               return
            endif
         endif
      endif
      append = .false.
      if (k == size(tokens, kind=I4P) - 1_I4P) append = keyword(tokens(k + 1_I4P)%text, 'append', 3_I4P)
      if (.not. allocated(name) .or. (k < size(tokens, kind=I4P) .and. .not. append) .or. &
          k < size(tokens, kind=I4P) - 1_I4P) then
         call fail('set print: "file" [append] or "-" expected', iostat, iomsg)
         return
      endif
      if (name == '-') then
         self%print_file = '-'
         return
      endif
      if (len(name) == 0) then
         self%print_file = ''
         return
      endif
      if (is_datablock(name)) then
         call self%symbols%string_of(name, text, found)
         if (.not. append .or. .not. found) call self%symbols%set_string(name, '')
         self%print_file = name
         return
      endif
      if (.not. append) then
         open(newunit=unit, file=name, status='replace', action='write', iostat=iostat)
         if (iostat /= 0_I4P) then
            call fail('set print: cannot write "'//name//'"', iostat, iomsg)
            return
         endif
         close(unit)
      endif
      self%print_file = name
      endsubroutine print_option

      subroutine histogram_title(toks, s)
      !< `title [tc|textcolor COLOR] [offset X,Y] [font F] [[no]enhanced]` of `set style histogram`, from token `s`
      !< (left on its last token): the color and offset of the group titles.
      type(token_object), intent(in) :: toks(:) !< Command tokens.
      integer(I4P), intent(inout)   :: s      !< Token counter.
      type(token_object), allocatable :: copy(:) !< Tokens with `lc` for the color word.
      type(line_style_object)       :: probe  !< Color read.
      real(R8P)                     :: v(2)   !< Offset.

      associate(panel => self%figure%panels(self%figure%current))
         do while (s < size(toks, kind=I4P))
            if (toks(s + 1_I4P)%text == 'tc' .or. keyword(toks(s + 1_I4P)%text, 'textcolor', 5_I4P)) then
               s = s + 1_I4P
               copy = toks
               copy(s)%text = 'lc'
               if (.not. line_option(copy, s, probe, iostat, iomsg, panel%linecolors, self%symbols, host=self, &
                     dash_patterns=self%figure%dashes)) return
               if (.not. allocated(probe%lc)) cycle
               if (index(probe%lc, '*') == 1) then
                  call fail('set style histogram title: variable and palette colors do not apply', iostat, iomsg)
                  return
               endif
               panel%hist_title_color = probe%lc
            elseif (toks(s + 1_I4P)%text == 'offset') then
               s = s + 1_I4P
               if (.not. next_real(toks, s, v(1), iostat, iomsg, self%symbols, host=self)) return
               v(2) = 0.0_R8P
               if (s < size(toks, kind=I4P)) then
                  if (toks(s + 1_I4P)%kind == TOKEN_COMMA) then
                     s = s + 1_I4P
                     if (.not. next_real(toks, s, v(2), iostat, iomsg, self%symbols, host=self)) return
                  endif
               endif
               panel%hist_title_offset = v
            elseif (toks(s + 1_I4P)%text == 'font') then
               ! the group titles' font
               s = s + 1_I4P
               if (.not. font_spec(self, toks, s, panel%hist_title_font, iostat, iomsg)) then
                  iomsg = 'set style histogram: title: '//iomsg
                  return
               endif
            elseif (is_word(toks(s + 1_I4P)%text, 'enhanced noenhanced')) then
               s = s + 1_I4P
            elseif (is_word(toks(s + 1_I4P)%text, 'boxed noboxed')) then
               ! the group titles on the background when text box style 0 is drawn (gnuplot's svg textbox)
               s = s + 1_I4P
               panel%hist_title_boxed = toks(s)%text == 'boxed' .and. self%textbox_drawn(0)
            else
               exit
            endif
         enddo
      endassociate
      endsubroutine histogram_title

      subroutine errorbars_option
      !< `set errorbars [small|large|fullwidth|SIZE] [front|back] [LINE PROPERTIES]`: the cap length of the error bars
      !< and boxplot whiskers (0 small, 1 large, the default; fullwidth taken as large), their line (`lc`, `lw`).
      type(line_style_object) :: probe !< Line read.
      real(R8P)               :: v     !< Size.
      integer(I4P)            :: s     !< Token counter.

      associate(panel => self%figure%panels(self%figure%current))
         panel%errorbar_size = 1.0_R8P
         if (allocated(panel%errorbar_color)) deallocate(panel%errorbar_color)
         panel%errorbar_lw = 0.0_R8P
         s = 2_I4P
         do while (s <= size(tokens, kind=I4P))
            if (keyword(tokens(s)%text, 'small', 2_I4P)) then
               panel%errorbar_size = 0.0_R8P
            elseif (keyword(tokens(s)%text, 'large', 2_I4P) .or. keyword(tokens(s)%text, 'fullwidth', 4_I4P)) then
               panel%errorbar_size = 1.0_R8P
            elseif (is_word(tokens(s)%text, 'front back')) then
               continue
            elseif (is_line_option(tokens(s)%text)) then
               if (.not. line_option(tokens, s, probe, iostat, iomsg, panel%linecolors, self%symbols, host=self, &
                     dash_patterns=self%figure%dashes)) return
               if (allocated(probe%lc)) then
                  if (index(probe%lc, '*') == 1) then
                     call fail('set errorbars: variable and palette colors do not apply', iostat, iomsg)
                     return
                  endif
                  panel%errorbar_color = probe%lc
               endif
               if (allocated(probe%lw)) panel%errorbar_lw = probe%lw
            elseif (to_number(tokens(s)%text, v) .and. s == 2_I4P) then
               if (v < 0.0_R8P) then
                  call fail('set errorbars: the size must not be negative', iostat, iomsg)
                  return
               endif
               panel%errorbar_size = v
            else
               call fail('set errorbars: unsupported option "'//tokens(s)%text//'" (small, large, fullwidth, SIZE, '// &
                         'front, back, lc, lw)', iostat, iomsg)
               return
            endif
            s = s + 1_I4P
         enddo
      endassociate
      endsubroutine errorbars_option

      subroutine table_option
      !< `set table ["file" | $NAME] [append] [separator whitespace|tab|comma|"c"] [markdown]`: plots write their points
      !< to the file (emptied unless `append`), to the datablock (likewise), or bare to the standard output; nothing is
      !< drawn until `unset table`. The separator, of `plot with table` only, stays until changed (gnuplot: tab).
      !< `markdown` (foresight) writes the tables as Markdown pipe tables, until the next `set table`.
      character(len=:), allocatable :: name   !< File or datablock name.
      integer(I4P)                  :: unit   !< File unit.
      integer(I4P)                  :: k      !< Last token of the name.
      logical                       :: append !< `append` given.
      logical                       :: found  !< Datablock found.
      integer(I4P)                  :: n      !< Tokens before the separator.

      n = size(tokens, kind=I4P)
      self%table_markdown = .false.
      if (n > 1_I4P) then
         if (tokens(n)%kind == TOKEN_WORD .and. tokens(n)%text == 'markdown') then
            self%table_markdown = .true.
            n = n - 1_I4P
         endif
      endif
      do k = 2_I4P, n
         if (tokens(k)%kind /= TOKEN_WORD .or. .not. keyword(tokens(k)%text, 'separator', 3_I4P)) cycle
         if (k /= n - 1_I4P) then
            call fail('set table: separator whitespace|tab|comma|"c" expected, last (before markdown)', iostat, iomsg)
            return
         endif
         if (tokens(k + 1_I4P)%kind == TOKEN_STRING .and. len(tokens(k + 1_I4P)%text) > 0) then
            self%table_sep = tokens(k + 1_I4P)%text(1:1)
         elseif (is_word(tokens(k + 1_I4P)%text, 'whitespace tab')) then
            self%table_sep = achar(9)
         elseif (tokens(k + 1_I4P)%text == 'comma') then
            self%table_sep = ','
         else
            call fail('set table: separator whitespace|tab|comma|"c" expected', iostat, iomsg)
            return
         endif
         n = k - 1_I4P
         exit
      enddo
      name = '-'
      k = 1_I4P
      if (n > 1_I4P) then
         if (.not. keyword(tokens(2)%text, 'append', 3_I4P) .or. tokens(2)%kind == TOKEN_STRING) then
            k = 2_I4P
            if (.not. string_expression(self, tokens, k, name, iostat, iomsg)) then
               iomsg = 'set table: '//iomsg
               return
            endif
         endif
      endif
      append = .false.
      if (k == n - 1_I4P) append = keyword(tokens(k + 1_I4P)%text, 'append', 3_I4P)
      if ((k < n .and. .not. append) .or. k < n - 1_I4P) then
         call fail('set table: "file" or $NAME [append] [separator S] [markdown] expected', iostat, iomsg)
         return
      endif
      if (len(name) == 0) name = '-'
      if (is_datablock(name)) then
         call self%symbols%string_of(name, text, found)
         if (.not. append .or. .not. found) call self%symbols%set_string(name, '')
      elseif (name /= '-' .and. .not. append) then
         open(newunit=unit, file=name, status='replace', action='write', iostat=iostat)
         if (iostat /= 0_I4P) then
            call fail('set table: cannot write "'//name//'"', iostat, iomsg)
            return
         endif
         close(unit)
      endif
      self%table = .true.
      self%table_file = name
      endsubroutine table_option

      subroutine fit_option
      !< `set fit [quiet|results|brief] [logfile "file"|nologfile] [limit E] [limit_abs E] [maxiter N|default]
      !< [start_lambda L] [lambda_factor F] [[no]prescale] [[no]errorscaling] [[no]errorvariables]`; bare, the defaults
      !< (silent, no log file, gnuplot's limits).
      character(len=:), allocatable :: word !< Option word.
      real(R8P)                     :: v    !< Number.
      integer(I4P)                  :: n    !< Integer.

      if (size(tokens) == 1) then
         self%fit_options = fit_settings()
         self%fit_verbosity = 'quiet'
         self%fit_logfile = ''
         self%fit_errorvariables = .true.
         self%fit_covariancevariables = .false.
         return
      endif
      i = 2_I4P
      do while (i <= size(tokens, kind=I4P))
         word = tokens(i)%text
         select case (word)
         case ('quiet', 'results', 'brief')
            self%fit_verbosity = word
         case ('log', 'logf', 'logfi', 'logfil', 'logfile')
            ! gnuplot's log$file
            if (i == size(tokens, kind=I4P)) then
               call fail('set fit logfile: a "file" is expected', iostat, iomsg)
               return
            endif
            i = i + 1_I4P
            if (tokens(i)%kind /= TOKEN_STRING .or. len(tokens(i)%text) == 0) then
               call fail('set fit logfile: a "file" is expected', iostat, iomsg)
               return
            endif
            self%fit_logfile = tokens(i)%text
         case ('nolog', 'nologf', 'nologfi', 'nologfil', 'nologfile')
            self%fit_logfile = ''
         case ('limit', 'limit_abs', 'start_lambda', 'lambda_factor', 'start-lambda', 'lambda-factor')
            ! gnuplot's start_lambda and lambda_factor (the hyphenated forms read too)
            if (word == 'start-lambda') word = 'start_lambda'
            if (word == 'lambda-factor') word = 'lambda_factor'
            if (.not. next_real(tokens, i, v, iostat, iomsg)) then
               iomsg = 'set fit '//word//': '//iomsg
               return
            endif
            if (.not. v > 0.0_R8P .and. word /= 'limit_abs' .and. word /= 'start_lambda') then
               call fail('set fit '//word//': a positive number is expected', iostat, iomsg)
               return
            endif
            select case (word)
            case ('limit')
               self%fit_options%limit = v
            case ('limit_abs')
               self%fit_options%limit_abs = max(0.0_R8P, v)
            case ('start_lambda')
               self%fit_options%start_lambda = max(0.0_R8P, v)
            case default
               self%fit_options%lambda_factor = v
            endselect
         case ('maxiter')
            if (i < size(tokens, kind=I4P)) then
               if (tokens(i + 1_I4P)%text == 'default') then
                  self%fit_options%maxiter = 0_I4P
                  i = i + 2_I4P
                  cycle
               endif
            endif
            if (.not. next_integer(tokens, i, n, iostat, iomsg)) then
               iomsg = 'set fit maxiter: '//iomsg
               return
            endif
            self%fit_options%maxiter = max(0_I4P, n)
         case ('prescale', 'noprescale')
            self%fit_options%prescale = word == 'prescale'
         case ('errorscaling', 'noerrorscaling')
            self%fit_options%errorscaling = word == 'errorscaling'
         case ('errorvariables', 'noerrorvariables')
            self%fit_errorvariables = word == 'errorvariables'
         case ('covariancevariables', 'nocovariancevariables')
            self%fit_covariancevariables = word == 'covariancevariables'
         case default
            call fail('set fit: unsupported option "'//word//'" (supported: quiet, results, brief, logfile, '// &
                      'nologfile, limit, limit_abs, maxiter, start_lambda, lambda_factor, [no]prescale, '// &
                      '[no]errorscaling, [no]errorvariables, [no]covariancevariables)', iostat, iomsg)
            return
         endselect
         i = i + 1_I4P
      enddo
      endsubroutine fit_option

      subroutine jitter_option
      !< gnuplot `set jitter [overlap [first] N] [spread S] [wrap W] [swarm|square|vertical]`: the overlapping points
      !< of `with points` spread out; bare: overlap 1 character, spread 1, no wrap, swarm (gnuplot's set_jitter).
      real(R8P) :: v !< A number.

      associate(panel => self%figure%panels(self%figure%current))
         panel%jitter_overlap = 1.0_R8P
         panel%jitter_first = .false.
         panel%jitter_spread = 1.0_R8P
         panel%jitter_wrap = 0.0_R8P
         panel%jitter_style = 0_I4P
         i = 2_I4P
         do while (i <= size(tokens, kind=I4P))
            if (keyword(tokens(i)%text, 'overlap', 4_I4P)) then
               if (i < size(tokens, kind=I4P)) then
                  if (is_word(tokens(i + 1_I4P)%text, 'first character')) then
                     panel%jitter_first = tokens(i + 1_I4P)%text == 'first'
                     i = i + 1_I4P
                  endif
               endif
               if (.not. next_real(tokens, i, v, iostat, iomsg, self%symbols, host=self)) then
                  iomsg = 'set jitter: overlap: '//iomsg
                  return
               endif
               panel%jitter_overlap = v
            elseif (tokens(i)%text == 'spread') then
               if (.not. next_real(tokens, i, v, iostat, iomsg, self%symbols, host=self)) then
                  iomsg = 'set jitter: spread: '//iomsg
                  return
               endif
               panel%jitter_spread = merge(v, 1.0_R8P, v > 0.0_R8P)
            elseif (tokens(i)%text == 'wrap') then
               if (.not. next_real(tokens, i, v, iostat, iomsg, self%symbols, host=self)) then
                  iomsg = 'set jitter: wrap: '//iomsg
                  return
               endif
               panel%jitter_wrap = v
            elseif (tokens(i)%text == 'swarm') then
               panel%jitter_style = 0_I4P
            elseif (tokens(i)%text == 'square') then
               panel%jitter_style = 1_I4P
            elseif (keyword(tokens(i)%text, 'vertical', 4_I4P)) then
               panel%jitter_style = 2_I4P
            else
               call fail('set jitter: unrecognized keyword "'//tokens(i)%text//'"', iostat, iomsg)
               return
            endif
            i = i + 1_I4P
         enddo
      endassociate
      endsubroutine jitter_option

      subroutine timestamp_option
      !< gnuplot `set timestamp ["format"] [top|bottom] [rotate|norotate] [offset X[,Y]] [font F] [textcolor C]`: the
      !< date and time in the bottom (top) left margin, in the format (gnuplot's asctime by default).
      type(token_object), allocatable :: copy(:)  !< Tokens with `lc` for the color word.
      type(line_style_object)         :: probe    !< Color read.
      character(len=:), allocatable   :: text     !< Format.
      real(R8P)                       :: v(2)     !< Offset.

      associate(panel => self%figure%panels(self%figure%current))
         panel%stamp = .true.
         i = 2_I4P
         do while (i <= size(tokens, kind=I4P))
            if (tokens(i)%kind == TOKEN_STRING .or. (tokens(i)%kind == TOKEN_WORD .and. &
                .not. is_word(tokens(i)%text, 'top bottom rotate norotate offset font textcolor tc'))) then
               if (.not. string_expression(self, tokens, i, text, iostat, iomsg)) then
                  iomsg = 'set timestamp: '//iomsg
                  return
               endif
               if (len(text) > len(panel%stamp_format)) then
                  call fail('set timestamp: the format is too long', iostat, iomsg)
                  return
               endif
               panel%stamp_format = text
            elseif (is_word(tokens(i)%text, 'top bottom')) then
               panel%stamp_top = tokens(i)%text == 'top'
            elseif (is_word(tokens(i)%text, 'rotate norotate')) then
               panel%stamp_rotate = tokens(i)%text == 'rotate'
            elseif (tokens(i)%text == 'offset') then
               if (.not. next_real(tokens, i, v(1), iostat, iomsg, self%symbols, host=self)) then
                  iomsg = 'set timestamp: offset: '//iomsg
                  return
               endif
               v(2) = 0.0_R8P
               if (i < size(tokens, kind=I4P)) then
                  if (tokens(i + 1_I4P)%kind == TOKEN_COMMA) then
                     i = i + 1_I4P
                     if (.not. next_real(tokens, i, v(2), iostat, iomsg, self%symbols, host=self)) then
                        iomsg = 'set timestamp: offset: '//iomsg
                        return
                     endif
                  endif
               endif
               panel%stamp_offset = v
            elseif (tokens(i)%text == 'font') then
               if (.not. font_spec(self, tokens, i, panel%stamp_font, iostat, iomsg)) then
                  iomsg = 'set timestamp: '//iomsg
                  return
               endif
            else
               copy = tokens
               copy(i)%text = 'lc'
               if (.not. line_option(copy, i, probe, iostat, iomsg, panel%linecolors, self%symbols, host=self, &
                     dash_patterns=self%figure%dashes)) return
               if (allocated(probe%lc)) then
                  if (index(probe%lc, '*') == 1 .or. len(probe%lc) > len(panel%stamp_color)) then
                     call fail('set timestamp: textcolor: variable and palette colors do not apply', iostat, iomsg)
                     return
                  endif
                  panel%stamp_color = probe%lc
               endif
            endif
            i = i + 1_I4P
         enddo
      endassociate
      endsubroutine timestamp_option

      subroutine linetype_option
      !< gnuplot `set linetype N [lc C] [lw W] [dt D] [pt P] [ps S] [pi I]`: linetype N redefined, persistent (`reset`
      !< keeps it); its color among the linetype colors (padded to whole cycles of the current ones, so that the higher
      !< linetypes still cycle as gnuplot's), the rest the defaults of its series; `set linetype cycle N` reuses the
      !< first N colors for the higher linetypes.
      type(line_style_object)       :: lt     !< Properties read.
      character(len=9), allocatable :: list(:) !< Linetype colors.
      integer(I4P)                  :: n      !< Linetype.
      integer(I4P)                  :: base   !< Colors of a cycle now.
      integer(I4P)                  :: m      !< Colors after.
      integer(I4P)                  :: k      !< Counter.

      i = 2_I4P
      if (size(tokens) >= 2) then
         if (tokens(2)%text == 'cycle') then
            if (.not. next_integer(tokens, i, n, iostat, iomsg)) then
               iomsg = 'set linetype cycle: '//iomsg
               return
            endif
            if (n < 1_I4P) then
               call fail('set linetype cycle: the cycle must be positive', iostat, iomsg)
               return
            endif
            associate(panel => self%figure%panels(self%figure%current))
               allocate(list(n))
               do k = 1_I4P, n
                  list(k) = default_color(k, self%figure%panels(self%figure%current)%linecolors)
               enddo
               panel%linecolors = list
            endassociate
            return
         endif
      endif
      i = 1_I4P
      ! a constant expression (`set for [i=1:3] linetype 10+i ...`)
      block
         real(R8P) :: v !< Linetype, as read.

         if (.not. next_real(tokens, i, v, iostat, iomsg, self%symbols, host=self)) then
            iomsg = 'set linetype: '//iomsg
            return
         endif
         if (v /= aint(v) .or. abs(v) > 1.0e6_R8P) then
            call fail('set linetype: the linetype must be an integer', iostat, iomsg)
            return
         endif
         n = nint(v, I4P)
      endblock
      if (n < 1_I4P .or. n > MAX_LINETYPES) then
         call fail('set linetype: the linetype must be between 1 and '//int_str(int(MAX_LINETYPES, I8P)), iostat, iomsg)
         return
      endif
      i = i + 1_I4P
      do while (i <= size(tokens, kind=I4P))
         if (.not. is_line_option(tokens(i)%text)) then
            call fail('set linetype: unsupported option "'//tokens(i)%text//'"', iostat, iomsg)
            return
         endif
         if (.not. line_option(tokens, i, lt, iostat, iomsg, self%figure%panels(self%figure%current)%linecolors, &
                               self%symbols, host=self, dash_patterns=self%figure%dashes)) then
            iomsg = 'set linetype: '//iomsg
            return
         endif
         i = i + 1_I4P
      enddo
      associate(panel => self%figure%panels(self%figure%current))
         ! `lc palette frac F`: the color of the current palette there (gnuplot's linetype of a palette fraction)
         if (allocated(lt%lc)) then
            if (lt%lc == trim(LC_PALETTE_FRAC)) lt%lc = hex_color(panel%palette%rgb(lt%palette))
         endif
         if (allocated(lt%lc)) then
            ! the names kept for the themes (black, white) as their #rrggbb; gnuplot's #AARRGGBB is kept as #rrggbbaa
            if (.not. ((len(lt%lc) == 7 .or. len(lt%lc) == 9) .and. lt%lc(1:1) == '#')) then
               block
                  integer(I4P) :: c(3) !< Channels.
                  logical      :: ok   !< A named color.

                  call named_color(lt%lc, c, ok)
                  if (.not. ok) then
                     call fail('set linetype: a fixed color is expected, not "'//lt%lc//'"', iostat, iomsg)
                     return
                  endif
                  lt%lc = hex_color(c)
               endblock
            endif
            base = 8_I4P
            if (allocated(panel%linecolors)) then
               if (size(panel%linecolors) > 0) base = size(panel%linecolors, kind=I4P)
            endif
            m = max(base, ((n + base - 1_I4P) / base) * base)
            allocate(list(m))
            do k = 1_I4P, m
               list(k) = default_color(k, self%figure%panels(self%figure%current)%linecolors)
            enddo
            list(n) = lt%lc
            panel%linecolors = list
         endif
         if (allocated(lt%lw)) panel%lt_lw(n) = lt%lw
         if (allocated(lt%dt)) panel%lt_dt(n) = lt%dt
         if (allocated(lt%pt)) panel%lt_pt(n) = lt%pt
         if (allocated(lt%ps)) panel%lt_ps(n) = lt%ps
      endassociate
      endsubroutine linetype_option

      subroutine dgrid3d_option(toks)
      !< gnuplot `set dgrid3d [ROWS[,COLS]] [qnorm [Q]|splines|gauss|cauchy|exp|box|hann [kdensity] [DX[,DY]]]`: the
      !< scattered data of splot gridded, ROWS points along y of COLS iso-curves of x (10, 10, qnorm 1 by default).
      type(token_object), intent(in) :: toks(:) !< The option tokens (passed: nvfortran 26.9 misreads host dummies).
      type(dgrid3d_object)           :: new     !< The settings read.
      integer(I4P)                   :: k       !< Token counter.
      integer(I4P)                   :: n       !< An integer read.
      real(R8P)                      :: v       !< A number read.

      new = self%figure%panels(self%figure%current)%dgrid3d
      new%kdensity = .false.
      k = 2_I4P
      if (k <= size(toks, kind=I4P)) then
         if (to_number(toks(k)%text, v) .or. scan(toks(k)%text(1:1), '(') > 0) then
            k = k - 1_I4P
            if (.not. next_integer(toks, k, n, iostat, iomsg, self%symbols, host=self)) return
            new%rows = n
            new%cols = n
            if (k < size(toks, kind=I4P)) then
               if (toks(k + 1_I4P)%kind == TOKEN_COMMA) then
                  k = k + 1_I4P
                  if (.not. next_integer(toks, k, n, iostat, iomsg, self%symbols, host=self)) return
                  new%cols = n
               endif
            endif
            k = k + 1_I4P
         endif
      endif
      do while (k <= size(toks, kind=I4P))
         select case (toks(k)%text)
         case ('qnorm')
            new%mode = DGRID_QNORM
            if (k < size(toks, kind=I4P)) then
               if (to_number(toks(k + 1_I4P)%text, v)) then
                  if (.not. next_integer(toks, k, n, iostat, iomsg, self%symbols, host=self)) return
                  new%norm = n
               endif
            endif
         case ('splines', 'spline')
            new%mode = DGRID_SPLINES
         case ('gauss', 'cauchy', 'exp', 'box', 'hann')
            select case (toks(k)%text)
            case ('gauss')
               new%mode = DGRID_GAUSS
            case ('cauchy')
               new%mode = DGRID_CAUCHY
            case ('exp')
               new%mode = DGRID_EXP
            case ('box')
               new%mode = DGRID_BOX
            case default
               new%mode = DGRID_HANN
            endselect
            if (k < size(toks, kind=I4P)) then
               if (keyword(toks(k + 1_I4P)%text, 'kdensity2d', 5_I4P)) then
                  new%kdensity = .true.
                  k = k + 1_I4P
               endif
            endif
            if (k < size(toks, kind=I4P)) then
               if (to_number(toks(k + 1_I4P)%text, v) .or. toks(k + 1_I4P)%text(1:1) == '(') then
                  if (.not. next_real(toks, k, v, iostat, iomsg, self%symbols, host=self)) return
                  new%scale = v
                  if (k < size(toks, kind=I4P)) then
                     if (toks(k + 1_I4P)%kind == TOKEN_COMMA) then
                        k = k + 1_I4P
                        if (.not. next_real(toks, k, v, iostat, iomsg, self%symbols, host=self)) return
                        new%scale(2) = v
                     endif
                  endif
               endif
            endif
         case default
            call fail('set dgrid3d: unrecognized keyword or unexpected value "'//toks(k)%text//'"', iostat, iomsg)
            return
         endselect
         k = k + 1_I4P
      enddo
      if (new%rows < 2_I4P .or. new%rows > 1000_I4P .or. new%cols < 2_I4P .or. new%cols > 1000_I4P) then
         call fail('set dgrid3d: number of grid points must be in [2:1000]', iostat, iomsg)
         return
      endif
      if (any(new%scale < 0.0_R8P)) then
         call fail('set dgrid3d: scale factors must be greater than zero', iostat, iomsg)
         return
      endif
      new%on = .true.
      self%figure%panels(self%figure%current)%dgrid3d = new
      endsubroutine dgrid3d_option

      subroutine cntrparam_option(toks)
      !< gnuplot `set cntrparam [linear|cubicspline|bspline] [points N] [order N] [levels [auto [N]|N|discrete z1,
      !< z2, ...|incremental start, step[, end]]] [firstlinetype N] [sorted|unsorted]`; alone, the defaults.
      type(token_object), intent(in) :: toks(:) !< The option tokens (passed: nvfortran 26.9 misreads host dummies).
      integer(I4P)                   :: k       !< Token counter.
      integer(I4P)                   :: n       !< An integer read.
      real(R8P)                      :: v       !< A number read.
      real(R8P), allocatable         :: list(:) !< Levels read.
      logical                        :: discrete !< Discrete levels, else incremental.

      associate(cnt => self%figure%panels(self%figure%current)%contour)
         if (size(toks) < 2) then
            cnt%npoints = 5_I4P
            cnt%kind = CONTOUR_LINEAR
            cnt%order = 4_I4P
            cnt%levels = 5_I4P
            cnt%levels_kind = LEVELS_AUTO
            cnt%firstlinetype = 0_I4P
            return
         endif
         k = 2_I4P
         do while (k <= size(toks, kind=I4P))
            if (keyword(toks(k)%text, 'points', 1_I4P)) then
               if (.not. next_integer(toks, k, n, iostat, iomsg, self%symbols, host=self)) return
               cnt%npoints = max(1_I4P, n)
            elseif (keyword(toks(k)%text, 'firstlinetype', 5_I4P)) then
               if (.not. next_integer(toks, k, n, iostat, iomsg, self%symbols, host=self)) return
               cnt%firstlinetype = n
            elseif (keyword(toks(k)%text, 'sorted', 4_I4P)) then
               cnt%sorted = .true.
            elseif (keyword(toks(k)%text, 'unsorted', 6_I4P)) then
               cnt%sorted = .false.
            elseif (keyword(toks(k)%text, 'linear', 2_I4P)) then
               cnt%kind = CONTOUR_LINEAR
            elseif (keyword(toks(k)%text, 'cubicspline', 1_I4P)) then
               cnt%kind = CONTOUR_CUBIC
            elseif (keyword(toks(k)%text, 'bspline', 1_I4P)) then
               cnt%kind = CONTOUR_BSPLINE
            elseif (keyword(toks(k)%text, 'order', 1_I4P)) then
               if (.not. next_integer(toks, k, n, iostat, iomsg, self%symbols, host=self)) return
               if (n < 2_I4P .or. n > 10_I4P) then
                  call fail('set cntrparam: bspline order must be in [2..10] range', iostat, iomsg)
                  return
               endif
               cnt%order = n
            elseif (keyword(toks(k)%text, 'levels', 2_I4P)) then
               if (k == size(toks, kind=I4P)) then
                  call fail('set cntrparam: levels needs auto [N], N, discrete or incremental', iostat, iomsg)
                  return
               endif
               k = k + 1_I4P
               if (keyword(toks(k)%text, 'discrete', 2_I4P) .or. keyword(toks(k)%text, 'incremental', 2_I4P)) then
                  discrete = keyword(toks(k)%text, 'discrete', 2_I4P)
                  ! the numbers comma separated to the end
                  allocate(list(0))
                  do
                     if (.not. next_real(toks, k, v, iostat, iomsg, self%symbols, host=self)) then
                        iomsg = 'set cntrparam: '//iomsg
                        return
                     endif
                     list = [list, v]
                     if (k >= size(toks, kind=I4P)) exit
                     if (toks(k + 1_I4P)%kind /= TOKEN_COMMA) exit
                     k = k + 1_I4P
                  enddo
                  if (discrete) then
                     cnt%levels_kind = LEVELS_DISCRETE
                     cnt%list = list
                     cnt%levels = size(list, kind=I4P)
                  else
                     if (size(list) < 2) then
                        call fail('set cntrparam: incremental needs start, step[, end]', iostat, iomsg)
                        return
                     endif
                     if (list(2) == 0.0_R8P) then
                        call fail('set cntrparam: increment cannot be 0', iostat, iomsg)
                        return
                     endif
                     cnt%levels_kind = LEVELS_INCREMENTAL
                     cnt%list = list(1:2)
                     ! gnuplot's count, truncated: 10,10,50 is 5 levels, 10,10,49 four
                     if (size(list) >= 3) cnt%levels = int((list(3) - list(1)) / list(2) + 1.0_R8P, I4P)
                  endif
                  deallocate(list)
               elseif (keyword(toks(k)%text, 'auto', 2_I4P)) then
                  cnt%levels_kind = LEVELS_AUTO
                  if (k < size(toks, kind=I4P)) then
                     if (toks(k + 1_I4P)%kind == TOKEN_WORD .and. .not. is_cntrparam_word(toks(k + 1_I4P)%text)) then
                        if (.not. next_integer(toks, k, n, iostat, iomsg, self%symbols, host=self)) return
                        cnt%levels = n
                     endif
                  endif
               else
                  k = k - 1_I4P
                  if (.not. next_integer(toks, k, n, iostat, iomsg, self%symbols, host=self)) return
                  if (cnt%levels_kind /= LEVELS_DISCRETE) cnt%levels = n
               endif
            else
               call fail("set cntrparam: expecting 'linear', 'cubicspline', 'bspline', 'points', 'levels' or "// &
                         "'order', found """//toks(k)%text//'"', iostat, iomsg)
               return
            endif
            k = k + 1_I4P
         enddo
      endassociate
      endsubroutine cntrparam_option

      subroutine cntrlabel_option(toks)
      !< gnuplot `set cntrlabel [format "fmt"] [font "f"] [start N] [interval N] [onecolor]`; alone, the defaults.
      type(token_object), intent(in) :: toks(:) !< The option tokens (passed: nvfortran 26.9 misreads host dummies).
      integer(I4P)                   :: k       !< Token counter.
      integer(I4P)                   :: n       !< An integer read.

      associate(cnt => self%figure%panels(self%figure%current)%contour)
         if (size(toks) < 2) then
            cnt%format = '%8.3g'
            cnt%onecolor = .false.
            return
         endif
         k = 2_I4P
         do while (k <= size(toks, kind=I4P))
            if (keyword(toks(k)%text, 'format', 4_I4P)) then
               k = k + 1_I4P
               if (k > size(toks, kind=I4P)) then
                  call fail('set cntrlabel: format needs a string', iostat, iomsg)
                  return
               endif
               cnt%format = toks(k)%text
            elseif (toks(k)%text == 'font') then
               k = k + 1_I4P
            elseif (keyword(toks(k)%text, 'onecolor', 3_I4P)) then
               cnt%onecolor = .true.
            elseif (toks(k)%text == 'start') then
               if (.not. next_integer(toks, k, n, iostat, iomsg, self%symbols, host=self)) return
               cnt%label_start = n
            elseif (keyword(toks(k)%text, 'interval', 3_I4P)) then
               if (.not. next_integer(toks, k, n, iostat, iomsg, self%symbols, host=self)) return
               cnt%label_interval = n
            else
               call fail('set cntrlabel: unexpected "'//toks(k)%text//'" (format, font, start, interval, onecolor)', &
                         iostat, iomsg)
               return
            endif
            k = k + 1_I4P
         enddo
      endassociate
      endsubroutine cntrlabel_option

      subroutine pm3d_option(toks)
      !< gnuplot `set pm3d [at b|s|t...] [interpolate N,M] [corners2color mean|geomean|harmean|rms|median|min|max|c1..c4]
      !< [implicit|explicit] [map] [clip|clip1in|clip4in] [border ...|noborder] [scansforward|scansbackward|
      !< scansautomatic|depthorder [base]] [flush begin|center|end] [[no]ftriangles] [[no]clipcb] [nohidden3d]`: the
      !< drawing order options and the border are read (a map view needs none); `set pm3d` alone is gnuplot's defaults,
      !< implicit, as `at` first; `map` is `at b` with `set view map` and the pm3d data and function styles.
      type(token_object), intent(in) :: toks(:) !< The option tokens (passed: nvfortran 26.9 misreads host dummies).
      type(pm3d_object)              :: fresh   !< Defaults.
      integer(I4P)                   :: k       !< Token counter.
      integer(I4P)                   :: n       !< A step count.
      character(len=:), allocatable  :: w       !< Option word.
      real(R8P)                      :: v       !< A number read.

      associate(pm => self%figure%panels(self%figure%current)%pm3d)
         if (size(toks) < 2) then
            pm = fresh
            pm%implicit = .true.
            return
         endif
         k = 2_I4P
         do while (k <= size(toks, kind=I4P))
            w = toks(k)%text
            if (w == 'at') then
               if (k == size(toks, kind=I4P)) then
                  call fail('set pm3d: at needs b, s or t', iostat, iomsg)
                  return
               endif
               k = k + 1_I4P
               if (verify(toks(k)%text, 'bst') /= 0 .or. len(toks(k)%text) > 6) then
                  call fail('set pm3d: at needs b, s or t, found "'//toks(k)%text//'"', iostat, iomsg)
                  return
               endif
               pm%at = toks(k)%text
               if (k == 3_I4P) pm%implicit = .true.
            elseif (keyword(w, 'interpolate', 6_I4P)) then
               if (.not. next_integer(toks, k, n, iostat, iomsg, self%symbols, host=self)) return
               pm%interp(1) = n
               if (k >= size(toks, kind=I4P)) then
                  call fail('set pm3d: interpolate needs N,M', iostat, iomsg)
                  return
               endif
               if (toks(k + 1_I4P)%kind /= TOKEN_COMMA) then
                  call fail('set pm3d: interpolate needs N,M', iostat, iomsg)
                  return
               endif
               k = k + 1_I4P
               if (.not. next_integer(toks, k, n, iostat, iomsg, self%symbols, host=self)) return
               pm%interp(2) = n
            elseif (keyword(w, 'corners2color', 9_I4P) .or. w == 'c2c') then
               if (k == size(toks, kind=I4P)) then
                  call fail('set pm3d: corners2color needs mean, geomean, harmean, rms, median, min, max, c1, c2, '// &
                            'c3 or c4', iostat, iomsg)
                  return
               endif
               k = k + 1_I4P
               select case (toks(k)%text)
               case ('mean')
                  pm%corners = CORNERS_MEAN
               case ('geomean')
                  pm%corners = CORNERS_GEOMEAN
               case ('harmean')
                  pm%corners = CORNERS_HARMEAN
               case ('rms')
                  pm%corners = CORNERS_RMS
               case ('median')
                  pm%corners = CORNERS_MEDIAN
               case ('min')
                  pm%corners = CORNERS_MIN
               case ('max')
                  pm%corners = CORNERS_MAX
               case ('c1', 'c2', 'c3', 'c4')
                  pm%corners = CORNERS_C1 + iachar(toks(k)%text(2:2)) - iachar('1')
               case default
                  call fail('set pm3d: corners2color needs mean, geomean, harmean, rms, median, min, max, c1, c2, '// &
                            'c3 or c4, found "'//toks(k)%text//'"', iostat, iomsg)
                  return
               endselect
            elseif (keyword(w, 'implicit', 1_I4P) .or. keyword(w, 'noexplicit', 3_I4P)) then
               pm%implicit = .true.
            elseif (keyword(w, 'explicit', 1_I4P) .or. keyword(w, 'noimplicit', 3_I4P)) then
               pm%implicit = .false.
            elseif (w == 'map') then
               pm%at = 'b'
               self%data_style = 'pm3d'
               self%function_style = 'pm3d'
               self%figure%panels(self%figure%current)%view3d%map = .true.
            elseif (w == 'clip4in' .or. keyword(w, 'clip4in', 5_I4P)) then
               pm%clip4in = .true.
               pm%clip_z = .false.
            elseif (keyword(w, 'clip1in', 5_I4P)) then
               pm%clip4in = .false.
               pm%clip_z = .false.
            elseif (keyword(w, 'clipz', 4_I4P)) then
               ! gnuplot's `clip` (`clip z`): smooth clipping at the z range
               pm%clip4in = .false.
               pm%clip_z = .true.
            elseif (keyword(w, 'border', 2_I4P)) then
               ! the quadrangles outlined, gnuplot's: black and 1 wide by default, `retrace` in their fill colors,
               ! else in the line properties given (lc, lt, lw; dt read)
               pm%border = .true.
               pm%border_color = 'black'
               pm%border_lw = 1.0_R8P
               do while (k < size(toks, kind=I4P))
                  if (toks(k + 1_I4P)%kind /= TOKEN_WORD) exit
                  if (toks(k + 1_I4P)%text == 'retrace') then
                     k = k + 1_I4P
                     pm%border_color = ''
                     cycle
                  endif
                  if (.not. is_line_option(toks(k + 1_I4P)%text)) exit
                  k = k + 1_I4P
                  block
                     type(line_style_object) :: probe !< Line properties read.

                     if (.not. line_option(toks, k, probe, iostat, iomsg, &
                                           self%figure%panels(self%figure%current)%linecolors, self%symbols, host=self, &
                                                 dash_patterns=self%figure%dashes)) then
                        iomsg = 'set pm3d: border: '//iomsg
                        return
                     endif
                     if (allocated(probe%lc)) then
                        if (index(probe%lc, '*') == 1) then
                           call fail('set pm3d: border: a color (lc variable, lc palette are not supported)', &
                                     iostat, iomsg)
                           return
                        endif
                        pm%border_color = probe%lc
                     endif
                     if (allocated(probe%lw)) pm%border_lw = probe%lw
                  endblock
               enddo
            elseif (keyword(w, 'noborder', 4_I4P)) then
               pm%border = .false.
            elseif (keyword(w, 'flush', 2_I4P)) then
               k = k + 1_I4P
            elseif (keyword(w, 'depthorder', 3_I4P)) then
               ! the quadrangles of every surface sorted by depth, drawn after them (gnuplot's depth queue); `base`: by
               ! the depth of the base below each (3D boxes)
               pm%direction = 3_I4P
               pm%base_sort = .false.
               if (k < size(toks, kind=I4P)) then
                  if (toks(k + 1_I4P)%text == 'base') then
                     k = k + 1_I4P
                     pm%base_sort = .true.
                  endif
               endif
            elseif (keyword(w, 'scansforward', 8_I4P)) then
               pm%direction = 1_I4P
            elseif (keyword(w, 'scansbackward', 9_I4P)) then
               pm%direction = 2_I4P
            elseif (keyword(w, 'scansautomatic', 9_I4P)) then
               pm%direction = 0_I4P
            elseif (keyword(w, 'ftriangles', 3_I4P) .or. &
                    keyword(w, 'noftriangles', 5_I4P) .or. w == 'clipcb' .or. w == 'noclipcb' .or. &
                    keyword(w, 'nohidden3d', 4_I4P)) then
               continue
            elseif (keyword(w, 'nolighting', 7_I4P)) then
               pm%strength = 0.0_R8P
            elseif (keyword(w, 'lighting', 5_I4P)) then
               ! gnuplot's parse_lighting_options: `lighting` alone primary 0.5, specular 0.2, no spotlight
               pm%strength = 0.5_R8P
               pm%spec = 0.2_R8P
               pm%spec2 = 0.0_R8P
               do while (k < size(toks, kind=I4P))
                  if (toks(k + 1_I4P)%text == 'primary') then
                     k = k + 1_I4P
                     if (.not. next_real(toks, k, v, iostat, iomsg, self%symbols, host=self)) return
                     pm%strength = min(1.0_R8P, max(0.0_R8P, v))
                  elseif (keyword(toks(k + 1_I4P)%text, 'specular', 4_I4P)) then
                     k = k + 1_I4P
                     if (.not. next_real(toks, k, v, iostat, iomsg, self%symbols, host=self)) return
                     pm%spec = min(1.0_R8P, max(0.0_R8P, v))
                  elseif (toks(k + 1_I4P)%text == 'spec2') then
                     k = k + 1_I4P
                     if (.not. next_real(toks, k, v, iostat, iomsg, self%symbols, host=self)) return
                     pm%spec2 = min(1.0_R8P, max(0.0_R8P, v))
                  else
                     exit
                  endif
               enddo
            elseif (keyword(w, 'spotlight', 4_I4P)) then
               ! gnuplot's parse_spotlight_options: the second light of `lighting spec2`
               do while (k < size(toks, kind=I4P))
                  select case (toks(k + 1_I4P)%text)
                  case ('rot_x')
                     k = k + 1_I4P
                     if (.not. next_real(toks, k, v, iostat, iomsg, self%symbols, host=self)) return
                     pm%spot_rot(1) = v
                  case ('rot_z')
                     k = k + 1_I4P
                     if (.not. next_real(toks, k, v, iostat, iomsg, self%symbols, host=self)) return
                     pm%spot_rot(2) = v
                  case ('Phong')
                     k = k + 1_I4P
                     if (.not. next_real(toks, k, v, iostat, iomsg, self%symbols, host=self)) return
                     pm%spot_phong = abs(v)
                  case ('default')
                     k = k + 1_I4P
                     pm%spot_rot = [50.0_R8P, 90.0_R8P]
                     pm%spot_rgb = 16711748_I4P
                     pm%spot_phong = 4.0_R8P
                  case default
                     if (.not. keyword(toks(k + 1_I4P)%text, 'rgbcolor', 3_I4P)) exit
                     k = k + 1_I4P
                     block
                        type(line_style_object)         :: probe !< Color read.
                        type(token_object), allocatable :: copy(:) !< Tokens, `lc` for the word.

                        copy = toks
                        copy(k)%text = 'lc'
                        if (.not. line_option(copy, k, probe, iostat, iomsg, &
                                              self%figure%panels(self%figure%current)%linecolors, self%symbols, host=self, &
                                                    dash_patterns=self%figure%dashes)) then
                           iomsg = 'set pm3d spotlight: '//iomsg
                           return
                        endif
                        if (allocated(probe%lc)) then
                           if (index(probe%lc, '#') == 1 .and. len(probe%lc) >= 7) &
                              read(probe%lc(2:7), '(Z6)') pm%spot_rgb
                        endif
                     endblock
                  endselect
               enddo
            elseif (keyword(w, 'hidden3d', 2_I4P)) then
               ! deprecated: hidden3d N, the border linetype
               if (k < size(toks, kind=I4P)) then
                  if (to_number(toks(k + 1_I4P)%text, v)) k = k + 1_I4P
               endif
            else
               call fail('set pm3d: unsupported option "'//w//'"', iostat, iomsg)
               return
            endif
            k = k + 1_I4P
         enddo
      endassociate
      endsubroutine pm3d_option

      subroutine view_option(toks)
      !< gnuplot `set view ROT_X[,ROT_Z[,SCALE[,SCALE_Z]]]` (empty fields keep theirs), `set view map [scale S]`,
      !< `set view [no]equal [xy|xyz]`, `set view azimuth A`, `set view projection xy` (the map) or `xz|yz`; `set view`
      !< alone keeps the view.
      type(token_object), intent(in) :: toks(:) !< The option tokens (passed: nvfortran 26.9 misreads host dummies).
      real(R8P)    :: v    !< A value.
      integer(I4P) :: f    !< Field: 1 rot_x, 2 rot_z, 3 scale, 4 scale_z.

      if (size(toks) < 2) return
      associate(view => self%figure%panels(self%figure%current)%view3d)
         select case (toks(2)%text)
         case ('map')
            view%map = .true.
            view%map_scale = 1.0_R8P
            view%projection = 0_I4P
            view%azimuth = 0.0_R8P
            i = 2_I4P
            if (size(toks) > 2) then
               if (toks(3)%text /= 'scale') then
                  call fail('set view map: scale S expected, found "'//toks(3)%text//'"', iostat, iomsg)
                  return
               endif
               i = 3_I4P
               if (.not. next_real(toks, i, view%map_scale, iostat, iomsg, self%symbols, host=self)) return
            endif
            if (.not. no_more(toks, i + 1_I4P, iostat, iomsg)) return
         case ('equal')
            view%equal = 1_I4P
            if (size(toks) > 2) then
               if (toks(3)%text == 'xyz') then
                  view%equal = 2_I4P
               elseif (toks(3)%text /= 'xy') then
                  call fail('set view equal: xy or xyz expected, found "'//toks(3)%text//'"', iostat, iomsg)
                  return
               endif
               if (.not. no_more(toks, 4_I4P, iostat, iomsg)) return
            endif
         case ('noequal')
            view%equal = 0_I4P
         case ('azimuth')
            i = 2_I4P
            if (.not. next_real(toks, i, view%azimuth, iostat, iomsg, self%symbols, host=self)) return
            if (.not. no_more(toks, i + 1_I4P, iostat, iomsg)) return
         case ('projection')
            if (size(toks) < 3) then
               call fail('set view projection: xy, xz or yz expected', iostat, iomsg)
               return
            endif
            if (.not. is_word(toks(3)%text, 'xy xz yz')) then
               call fail('set view projection: xy, xz or yz expected, found "'//toks(3)%text//'"', iostat, iomsg)
               return
            endif
            call self%figure%set_view(projection=toks(3)%text)
            if (toks(3)%text == 'xy') view%map_scale = 1.0_R8P
            if (.not. no_more(toks, 4_I4P, iostat, iomsg)) return
         case default
            ! ROT_X, ROT_Z, SCALE, SCALE_Z, each may be empty
            f = 1_I4P
            i = 1_I4P
            do while (i < size(toks, kind=I4P))
               if (toks(i + 1_I4P)%kind == TOKEN_COMMA) then
                  f = f + 1_I4P
                  i = i + 1_I4P
                  cycle
               endif
               if (f > 4_I4P) then
                  call fail('set view: at most ROT_X, ROT_Z, SCALE, SCALE_Z', iostat, iomsg)
                  return
               endif
               if (.not. next_real(toks, i, v, iostat, iomsg, self%symbols, host=self)) then
                  iomsg = 'set view: '//iomsg
                  return
               endif
               select case (f)
               case (1_I4P)
                  if (v < 0.0_R8P .or. v > 360.0_R8P) then
                     call fail('set view: rot_x must be in [0:360] degrees', iostat, iomsg)
                     return
                  endif
                  view%rot_x = v
               case (2_I4P)
                  if (v < 0.0_R8P .or. v > 360.0_R8P) then
                     call fail('set view: rot_z must be in [0:360] degrees', iostat, iomsg)
                     return
                  endif
                  view%rot_z = v
               case (3_I4P)
                  if (v < 1.0e-6_R8P) then
                     call fail('set view: scale must be > 0', iostat, iomsg)
                     return
                  endif
                  view%scale = v
               case default
                  if (v < 1.0e-6_R8P) then
                     call fail('set view: zscale must be > 0', iostat, iomsg)
                     return
                  endif
                  view%zscale = v
               endselect
            enddo
            view%map = .false.
            view%projection = 0_I4P
         endselect
      endassociate
      endsubroutine view_option

      subroutine xyplane_option(toks)
      !< gnuplot `set xyplane at Z`, `set xyplane relative F`, `set xyplane F` and `set ticslevel F`: the base plane at
      !< the height Z, or F times the z range below the range.
      type(token_object), intent(in) :: toks(:) !< The option tokens (passed: nvfortran 26.9 misreads host dummies).
      associate(view => self%figure%panels(self%figure%current)%view3d)
         i = 1_I4P
         if (size(toks) < 2) then
            call fail('set '//option//': a value expected', iostat, iomsg)
            return
         endif
         if (toks(2)%text == 'at') then
            i = 2_I4P
            if (.not. next_real(toks, i, view%xyplane_z, iostat, iomsg, self%symbols, host=self)) return
            view%xyplane_at = .true.
         else
            if (toks(2)%text == 'relative') i = 2_I4P
            if (.not. next_real(toks, i, view%ticslevel, iostat, iomsg, self%symbols, host=self)) return
            view%xyplane_at = .false.
         endif
         if (.not. no_more(toks, i + 1_I4P, iostat, iomsg)) return
      endassociate
      endsubroutine xyplane_option

      subroutine key_option
      !< `set key [on|off] [left|right|center] [top|bottom|center] [box|nobox] [inside|outside|below|above|lmargin|
      !< rmargin|tmargin|bmargin|at POSITION] [horizontal|vertical] [autotitle [columnhead]|noautotitle]`; POSITION is
      !< `[SYSTEM] X, [SYSTEM] Y`, SYSTEM `first` (default), `second`, `graph` or `screen`, y taking the one of x.
      character(len=:), allocatable :: words  !< Position words.
      logical                       :: on     !< Key on.
      logical, allocatable          :: box    !< Box, unallocated if not given.
      real(R8P), allocatable        :: at(:)  !< Key position, unallocated if not given.
      character(len=6)              :: sys(2) !< Coordinate systems of the position.
      logical                       :: placed !< A coordinate read.
      real(R8P)                     :: v      !< A number.
      real(R8P)                     :: xy(2)  !< An offset.

      on = .true.
      words = ''
      i = 1_I4P
      do while (i < size(tokens, kind=I4P))
         i = i + 1_I4P
         select case (tokens(i)%text)
         case ('at')
            allocate(at(2))
            call key_coordinate(tokens, i, at(1), sys(1), 'first ', placed)
            if (.not. placed) return
            if (i >= size(tokens, kind=I4P)) then
               call fail('set key at: X, Y expected', iostat, iomsg)
               return
            endif
            i = i + 1_I4P
            if (tokens(i)%kind /= TOKEN_COMMA) then
               call fail('set key at: X, Y expected', iostat, iomsg)
               return
            endif
            call key_coordinate(tokens, i, at(2), sys(2), sys(1), placed)
            if (.not. placed) return
         case ('autotitle', 'auto')
            self%autotitle = 'file'
            if (i < size(tokens, kind=I4P)) then
               ! `col`, `column`, `columnhead`: gnuplot's col$umnheader, not the `columns N` option
               if (keyword(tokens(i + 1_I4P)%text, 'columnheader', 3_I4P)) then
                  self%autotitle = 'columnhead'
                  i = i + 1_I4P
               endif
            endif
         case ('noautotitle')
            self%autotitle = 'none'
         case ('columnhead', 'columnheader')
            if (i == 2_I4P) then
               call fail('set key: columnhead goes after autotitle', iostat, iomsg)
               return
            endif
            if (tokens(i - 1_I4P)%text /= 'autotitle' .and. tokens(i - 1_I4P)%text /= 'auto') then
               call fail('set key: columnhead goes after autotitle', iostat, iomsg)
               return
            endif
         case ('on')
            on = .true.
         case ('off')
            on = .false.
         case ('box')
            box = .true.
         case ('nobox')
            box = .false.
         case ('left', 'right', 'center', 'top', 'bottom', 'inside', 'ins', 'outside', 'out', 'below', 'under', 'above', &
               'over', 'horizontal', 'horiz', 'vertical', 'vert', 'lmargin', 'lm', 'rmargin', 'rm', 'tmargin', 'tm', &
               'bmargin', 'bm')
            words = words//' '//tokens(i)%text
         case ('cent')
            words = words//' center'
         case ('bot')
            words = words//' bottom'
         case ('reverse', 'noreverse')
            call self%figure%set_key_style(reverse=tokens(i)%text == 'reverse')
         case ('Left', 'Right')
            call self%figure%set_key_style(left=tokens(i)%text == 'Left')
         case ('invert', 'noinvert')
            call self%figure%set_key_style(invert=tokens(i)%text == 'invert')
         case ('opaque', 'noopaque')
            call self%figure%set_key_style(opaque=tokens(i)%text == 'opaque')
         case ('samplen')
            if (.not. next_real(tokens, i, v, iostat, iomsg, self%symbols, host=self)) return
            call self%figure%set_key_style(samplen=max(0.0_R8P, v))
         case ('width')
            if (.not. next_real(tokens, i, v, iostat, iomsg, self%symbols, host=self)) return
            call self%figure%set_key_style(width=v)
         case ('offset')
            ! each coordinate in characters (the default), screen or graph fractions; y in the system of x unless
            ! given, as gnuplot
            block
               integer(I4P) :: units(2) !< Coordinate systems: 0 characters, 1 screen, 2 graph.

               units = 0_I4P
               if (i < size(tokens, kind=I4P)) then
                  select case (tokens(i + 1_I4P)%text)
                  case ('screen')
                     units(1) = 1_I4P
                     i = i + 1_I4P
                  case ('graph')
                     units(1) = 2_I4P
                     i = i + 1_I4P
                  case ('character', 'char', 'first', 'second')
                     units(1) = 0_I4P
                     i = i + 1_I4P
                  endselect
               endif
               if (.not. next_real(tokens, i, xy(1), iostat, iomsg, self%symbols, host=self)) return
               if (i >= size(tokens, kind=I4P)) then
                  call fail('set key: offset X,Y expected', iostat, iomsg)
                  return
               endif
               if (tokens(i + 1_I4P)%kind /= TOKEN_COMMA) then
                  call fail('set key: offset X,Y expected', iostat, iomsg)
                  return
               endif
               i = i + 1_I4P
               units(2) = units(1)
               if (i < size(tokens, kind=I4P)) then
                  select case (tokens(i + 1_I4P)%text)
                  case ('screen')
                     units(2) = 1_I4P
                     i = i + 1_I4P
                  case ('graph')
                     units(2) = 2_I4P
                     i = i + 1_I4P
                  case ('character', 'char', 'first', 'second')
                     units(2) = 0_I4P
                     i = i + 1_I4P
                  endselect
               endif
               if (.not. next_real(tokens, i, xy(2), iostat, iomsg, self%symbols, host=self)) return
               call self%figure%set_key_style(offset=xy)
               self%figure%panels(self%figure%current)%key_offset_unit = units
            endblock
         case ('title')
            ! a string expression, or nothing (no title)
            if (i < size(tokens, kind=I4P)) then
               if (.not. is_word(tokens(i + 1_I4P)%text, 'font noenhanced enhanced box nobox')) then
                  i = i + 1_I4P
                  if (.not. string_expression(self, tokens, i, text, iostat, iomsg)) then
                     iomsg = 'set key title: '//iomsg
                     return
                  endif
                  call self%figure%set_key_style(title=text, title_justify='center')
                  ! `left|center|right` right after the title: its justification, not the key's place
                  if (i < size(tokens, kind=I4P)) then
                     if (is_word(tokens(i + 1_I4P)%text, 'left center centre right')) then
                        i = i + 1_I4P
                        call self%figure%set_key_style(title_justify=tokens(i)%text)
                     endif
                  endif
                  ! `font` right after the title: the title's font, not the key's (gnuplot: `key title is "T" font`)
                  if (i < size(tokens, kind=I4P)) then
                     if (tokens(i + 1_I4P)%text == 'font') then
                        i = i + 1_I4P
                        if (.not. font_spec(self, tokens, i, self%figure%panels(self%figure%current)%key_title_font, &
                                            iostat, iomsg)) then
                           iomsg = 'set key title: '//iomsg
                           return
                        endif
                     endif
                  endif
                  cycle
               endif
            endif
            call self%figure%set_key_style(title='')
         case ('notitle')
            call self%figure%set_key_style(title='')
         case ('font')
            if (.not. font_spec(self, tokens, i, self%figure%panels(self%figure%current)%key_font, iostat, iomsg)) then
               iomsg = 'set key: '//iomsg
               return
            endif
         case ('noenhanced', 'noenh', 'enhanced', 'enh')
            ! the key's texts as they are, or as enhanced text
            self%figure%panels(self%figure%current)%key_plain = tokens(i)%text(1:2) == 'no'
         case ('default')
            words = ' top right inside vertical'
            box = .false.
            call self%figure%set_key_style(reverse=.false., left=.false., invert=.false., opaque=.false., samplen=-1.0_R8P, &
                                     width=0.0_R8P, title='', offset=[0.0_R8P, 0.0_R8P])
            self%autotitle = 'file'
            associate(panel => self%figure%panels(self%figure%current))
               panel%key_title_font = font_object()
               panel%key_spacing = 1.0_R8P
               panel%key_height = 0.0_R8P
               panel%key_maxrows = 0_I4P
               panel%key_maxcols = 0_I4P
               panel%key_columns = 0_I4P
               panel%key_tc = ''
               panel%key_box_lc = ''
               panel%key_box_lw = 1.0_R8P
               panel%key_box_dt = 1_I4P
            endassociate
         case ('spacing')
            ! the row spacing, in rows
            if (.not. next_real(tokens, i, v, iostat, iomsg, self%symbols, host=self)) return
            self%figure%panels(self%figure%current)%key_spacing = max(0.0_R8P, v)
         case ('height')
            ! characters added to the key height
            if (.not. next_real(tokens, i, v, iostat, iomsg, self%symbols, host=self)) return
            self%figure%panels(self%figure%current)%key_height = v
         case ('col', 'cols', 'colu', 'colum', 'column', 'columns')
            ! gnuplot `columns N`: the key in N columns, filled top down
            if (.not. next_real(tokens, i, v, iostat, iomsg, self%symbols, host=self)) return
            self%figure%panels(self%figure%current)%key_columns = min(100_I4P, max(0_I4P, nint(v, I4P)))
         case ('maxrow', 'maxrows', 'maxcol', 'maxcols', 'maxcolu', 'maxcolum', 'maxcolumn', 'maxcolumns')
            ! the most rows of a vertical key, the most columns of a horizontal one; `auto` as many as fit
            block
               integer(I4P)                  :: most  !< Rows or columns, 0 for auto.
               character(len=:), allocatable :: which !< The option word.

               which = tokens(i)%text
               if (which == 'maxrow') which = 'maxrows'
               most = 0_I4P
               if (i < size(tokens, kind=I4P)) then
                  if (keyword(tokens(i + 1_I4P)%text, 'automatic', 1_I4P)) then
                     i = i + 1_I4P
                  else
                     if (.not. next_real(tokens, i, v, iostat, iomsg, self%symbols, host=self)) return
                     most = max(0_I4P, nint(v, I4P))
                  endif
               endif
               if (which == 'maxrows') then
                  self%figure%panels(self%figure%current)%key_maxrows = most
               else
                  self%figure%panels(self%figure%current)%key_maxcols = most
               endif
            endblock
         case ('tc', 'textcolor', 'textc', 'textco', 'textcol', 'textcolo')
            ! the titles in a color, or each in its series' (`variable`)
            if (i < size(tokens, kind=I4P)) then
               if (tokens(i + 1_I4P)%text == 'variable') then
                  i = i + 1_I4P
                  self%figure%panels(self%figure%current)%key_tc = 'variable'
                  cycle
               endif
               ! `rgb variable`, as gnuplot: each title in its series' color
               if (i + 1_I4P < size(tokens, kind=I4P)) then
                  if (is_word(tokens(i + 1_I4P)%text, 'rgb rgbcolor') .and. tokens(i + 2_I4P)%text == 'variable') then
                     i = i + 2_I4P
                     self%figure%panels(self%figure%current)%key_tc = 'variable'
                     cycle
                  endif
               endif
            endif
            block
               type(token_object), allocatable :: copy(:) !< Tokens with `lc` for the color word.
               type(line_style_object)         :: probe   !< Color read.

               copy = tokens
               copy(i)%text = 'lc'
               if (.not. line_option(copy, i, probe, iostat, iomsg, self%figure%panels(self%figure%current)% &
                                     linecolors, self%symbols, host=self, dash_patterns=self%figure%dashes)) return
               if (allocated(probe%lc)) then
                  if (index(probe%lc, '*') == 1) then
                     call fail('set key textcolor: palette colors do not apply', iostat, iomsg)
                     return
                  endif
                  self%figure%panels(self%figure%current)%key_tc = probe%lc
               endif
            endblock
         case ('lt', 'linetype', 'lw', 'linewidth', 'lc', 'linecolor', 'dt', 'dashtype', 'ls', 'linestyle')
            ! the line of the key box
            block
               type(line_style_object) :: probe !< Line read.

               if (tokens(i)%text == 'ls' .or. tokens(i)%text == 'linestyle') then
                  if (.not. next_real(tokens, i, v, iostat, iomsg, self%symbols, host=self)) return
                  call apply_line_style(self%line_styles, nint(v, I4P), probe, &
                                        self%figure%panels(self%figure%current)%linecolors)
               elseif (.not. line_option(tokens, i, probe, iostat, iomsg, self%figure%panels(self%figure%current)% &
                                         linecolors, self%symbols, host=self, dash_patterns=self%figure%dashes)) then
                  return
               endif
               associate(panel => self%figure%panels(self%figure%current))
                  if (allocated(probe%lc)) then
                     if (index(probe%lc, '*') == 1 .or. len(probe%lc) > len(panel%key_box_lc)) then
                        call fail('set key box: variable and palette colors do not apply', iostat, iomsg)
                        return
                     endif
                     panel%key_box_lc = probe%lc
                  endif
                  if (allocated(probe%lw)) panel%key_box_lw = probe%lw
                  if (allocated(probe%dt)) panel%key_box_dt = probe%dt
               endassociate
            endblock
         case ('fixed')
            ! the key of splot: a 2D key as it is
            continue
         case default
            call fail('set key: unsupported option "'//tokens(i)%text//'" (supported: on, off, left, right, center, '// &
                      'top, bottom, box, nobox, inside, outside, below, above, lmargin, rmargin, tmargin, bmargin, '// &
                      'at, horizontal, vertical, reverse, Left, Right, invert, opaque, samplen, spacing, width, height, '// &
                      'columns, maxrows, maxcols, offset, title, font, textcolor, lt, lw, lc, dt, ls, noenhanced, default, '// &
                      'autotitle [columnhead], noautotitle)', iostat, iomsg)
            return
         endselect
      enddo
      if (allocated(at)) then
         call self%figure%set_key(on, position=words, box=box, at=at, system=sys(1)//' '//sys(2))
      else
         call self%figure%set_key(on, position=words, box=box)
      endif
      endsubroutine key_option

      subroutine key_coordinate(toks, k, v, system, default, ok)
      !< The coordinate after token `k` of `toks` (`set key at`), `[SYSTEM] NUMBER`, advancing `k` to its number;
      !< `system` the one given, else `default`. Fails the command if malformed. The tokens and their counter passed,
      !< not host associated: called from key_option, nvfortran 26.9 gave it the host's `tokens` with size 1.
      type(token_object), intent(in)    :: toks(:) !< Option tokens.
      integer(I4P),       intent(inout) :: k       !< Token counter.
      real(R8P),          intent(out)   :: v       !< Coordinate.
      character(len=6),   intent(out)   :: system  !< Its coordinate system.
      character(len=6),   intent(in)    :: default !< System if none is given.
      logical,            intent(out)   :: ok      !< Read.

      ok = .false.
      v = 0.0_R8P
      system = default
      if (k >= size(toks, kind=I4P)) then
         call fail('set key at: X, Y expected', iostat, iomsg)
         return
      endif
      if (is_word(toks(k + 1_I4P)%text, 'first second graph screen')) then
         k = k + 1_I4P
         system = toks(k)%text
      elseif (keyword(toks(k + 1_I4P)%text, 'character', 4_I4P) .or. toks(k + 1_I4P)%text == 'polar') then
         call fail('set key at: '//toks(k + 1_I4P)%text//' coordinates are not supported (first, second, graph, '// &
                   'screen are)', iostat, iomsg)
         return
      endif
      if (k >= size(toks, kind=I4P)) then
         call fail('set key at: X, Y expected', iostat, iomsg)
         return
      endif
      k = k + 1_I4P
      if (.not. to_number(toks(k)%text, v)) then
         call fail('set key at: a number is expected, found "'//toks(k)%text//'"', iostat, iomsg)
         return
      endif
      ok = .true.
      endsubroutine key_coordinate

      subroutine colorbox_option
      !< `set colorbox [vertical|horizontal] [default|user] [origin X,Y] [size W,H] [border|bdefault|noborder]
      !< [invert|noinvert] [front]`, gnuplot's keywords and abbreviations; bare, the box returns to the default place.
      logical, allocatable   :: horizontal !< Orientation, if given.
      logical, allocatable   :: user       !< Placement, if given.
      logical, allocatable   :: border     !< Frame, if given.
      logical, allocatable   :: invert     !< Inversion, if given.
      real(R8P), allocatable :: origin(:)  !< User box origin, if given.
      real(R8P), allocatable :: box(:)     !< User box size, if given.
      character(len=:), allocatable :: word !< Option word.
      real(R8P)              :: pair(2)    !< Two numbers.

      if (size(tokens) == 1) then
         call self%figure%set_colorbox(.true.)
         return
      endif
      i = 2_I4P
      do while (i <= size(tokens, kind=I4P))
         word = tokens(i)%text
         if (tokens(i)%kind /= TOKEN_WORD) then
            call fail('set colorbox: unexpected "'//word//'"', iostat, iomsg)
            return
         elseif (keyword(word, 'vertical', 1_I4P)) then
            horizontal = .false.
         elseif (keyword(word, 'horizontal', 1_I4P)) then
            horizontal = .true.
         elseif (keyword(word, 'default', 3_I4P)) then
            user = .false.
         elseif (keyword(word, 'user', 1_I4P)) then
            user = .true.
         elseif (keyword(word, 'origin', 1_I4P)) then
            if (.not. number_pair(tokens, 'origin', pair)) return
            origin = pair
         elseif (keyword(word, 'size', 1_I4P)) then
            if (.not. number_pair(tokens, 'size', pair)) return
            if (any(pair <= 0.0_R8P)) then
               call fail('set colorbox: the size must be positive', iostat, iomsg)
               return
            endif
            box = pair
         elseif (keyword(word, 'bdefault', 2_I4P) .or. keyword(word, 'border', 2_I4P)) then
            border = .true.
            if (i < size(tokens, kind=I4P)) then
               if (to_number(tokens(i + 1_I4P)%text, pair(1))) then
                  call fail('set colorbox: border line types are not supported (border or noborder)', iostat, iomsg)
                  return
               endif
            endif
         elseif (keyword(word, 'noborder', 4_I4P)) then
            border = .false.
         elseif (keyword(word, 'invert', 3_I4P)) then
            invert = .true.
         elseif (keyword(word, 'noinvert', 5_I4P)) then
            invert = .false.
         elseif (keyword(word, 'front', 2_I4P)) then
            continue
         elseif (keyword(word, 'back', 2_I4P)) then
            call fail('set colorbox: back is not supported (the box is drawn in front)', iostat, iomsg)
            return
         else
            call fail('set colorbox: unsupported option "'//word//'"', iostat, iomsg)
            return
         endif
         i = i + 1_I4P
      enddo
      call self%figure%set_colorbox(.true., horizontal=horizontal, user=user, origin=origin, size=box, border=border, &
                                    invert=invert)
      endsubroutine colorbox_option

      function number_pair(toks, name, pair) result(ok)
      !< Read `X,Y` after the `name` keyword at token `i` into `pair`, leaving `i` on Y.
      type(token_object), intent(in)  :: toks(:) !< Command tokens.
      character(len=*),   intent(in)  :: name    !< Keyword, for messages.
      real(R8P),          intent(out) :: pair(2) !< X and Y.
      logical                         :: ok      !< Read.

      ok = i + 3_I4P <= size(toks, kind=I4P)
      if (ok) ok = toks(i + 2_I4P)%kind == TOKEN_COMMA .and. to_number(toks(i + 1_I4P)%text, pair(1)) .and. &
                   to_number(toks(i + 3_I4P)%text, pair(2))
      if (.not. ok) then
         call fail('set colorbox: '//name//' needs X,Y', iostat, iomsg)
         return
      endif
      i = i + 3_I4P
      endfunction number_pair

      subroutine colorsequence_option
      !< `set colorsequence default|podo|classic` (gnuplot's linetype colors), or foresight's `NAME [N]`: the first N
      !< colors (8 by default) of a categorical order (`batlowS`, ..., any case).
      character(len=9), allocatable :: list(:) !< Colors.
      character(len=:), allocatable :: bad     !< Problem.
      real(R8P)                     :: v       !< Number of colors.
      integer(I4P)                  :: n       !< Number of colors.
      logical                       :: ok      !< Number read.

      if (size(tokens) < 2) then
         call fail('set colorsequence: default, podo, classic or a categorical order (batlowS, ...) expected', &
                   iostat, iomsg)
         return
      endif
      n = 0_I4P
      if (size(tokens) > 3) then
         call fail('set colorsequence: unexpected "'//tokens(4)%text//'"', iostat, iomsg)
         return
      elseif (size(tokens) == 3) then
         call real_from_decimal(tokens(3)%text, v, ok)
         if (ok) ok = .not. any(tokens(2)%text == ['default', 'podo   ', 'classic'])
         if (ok) ok = v >= 1.0_R8P .and. v <= 100.0_R8P .and. v == aint(v)
         if (.not. ok) then
            call fail('set colorsequence: "'//tokens(3)%text//'" (a categorical order takes 1 to 100 colors; '// &
                      'default, podo and classic none)', iostat, iomsg)
            return
         endif
         n = int(v, I4P)
      endif
      call sequence_colors(tokens(2)%text, n, list, bad)
      if (len(bad) > 0) then
         call fail('set colorsequence: '//bad, iostat, iomsg)
         return
      endif
      associate(panel => self%figure%panels(self%figure%current))
         if (allocated(panel%linecolors)) deallocate(panel%linecolors)
         if (size(list) > 0) panel%linecolors = list
      endassociate
      endsubroutine colorsequence_option

      subroutine colormap_option
      !< gnuplot 6.0's `set colormap new NAME` (the current palette saved as NAME, for `lc palette NAME`) and `set
      !< colormap NAME range [min:max]` (its own range, else the color axis').
      integer(I4P)          :: k     !< Colormap index.
      integer(I4P)          :: colon !< Range separator.
      type(colormap_object) :: map   !< New colormap.

      if (size(tokens) == 3) then
         if (tokens(2)%text == 'new') then
            map%palette = self%figure%panels(self%figure%current)%palette
            k = colormap_index(self, tokens(3)%text)
            if (.not. allocated(self%colormap_names)) allocate(self%colormap_names(0), self%colormaps(0))
            if (k == 0_I4P) then
               self%colormap_names = [self%colormap_names, [character(len=64) :: tokens(3)%text]]
               self%colormaps = [self%colormaps, map]
            else
               self%colormaps(k) = map
            endif
            return
         endif
      endif
      if (size(tokens) == 4) then
         if (tokens(3)%text == 'range' .and. tokens(4)%kind == TOKEN_RANGE) then
            k = colormap_index(self, tokens(2)%text)
            if (k == 0_I4P) then
               call fail('set colormap: no colormap "'//tokens(2)%text//'" (set colormap new NAME)', iostat, iomsg)
               return
            endif
            colon = index(tokens(4)%text, ':', kind=I4P)
            if (colon == 0_I4P) then
               call fail('set colormap: range [min:max] expected', iostat, iomsg)
               return
            endif
            associate(map_k => self%colormaps(k))
               call range_value(self, tokens(4)%text(1:colon - 1_I4P), map_k%range(1), iostat, iomsg)
               if (iostat /= 0_I4P) return
               call range_value(self, tokens(4)%text(colon + 1_I4P:), map_k%range(2), iostat, iomsg)
               if (iostat /= 0_I4P) return
               map_k%ranged = .true.
            endassociate
            return
         endif
      endif
      call fail('set colormap: new NAME or NAME range [min:max] expected', iostat, iomsg)
      endsubroutine colormap_option

      subroutine palette_option
      !< `set palette [WORDS]`: checked on a copy, then applied (see foresight_palette). `file 'f' [index N] [every E]
      !< [using U]` reads a gradient as gnuplot: 4 columns gray:r:g:b, or 3 columns r:g:b evenly spaced (default: 4
      !< if the rows have a 4th column), components 0 to 1 (clipped), `#` comments skipped, no blank lines.
      !< `functions R, G, B`: three expressions of `gray` (0 to 1), clipped to 0..1, the components of the model (RGB or
      !< HSV), sampled at 1025 gray levels into a gradient (linear between them, far below a color step).
      type(palette_object)                 :: probe  !< Palette the words are tried on.
      character(len=:), allocatable        :: formulas(:) !< `functions` expressions, empty if none.
      character(len=:), allocatable        :: words  !< Palette words.
      character(len=:), allocatable        :: after  !< Palette words after the file.
      character(len=:), allocatable        :: bad    !< Unknown word.
      character(len=:), allocatable        :: file   !< Palette file.
      character(len=:), allocatable        :: word   !< Modifier argument.
      type(datafile_object)                :: pdata  !< Palette file data.
      type(expression_object), allocatable :: pfields(:) !< `using` fields.
      real(R8P), allocatable               :: rows(:,:)  !< Gradient rows.
      real(R8P), allocatable               :: pos(:)     !< Gradient positions.
      integer(I4P)                         :: pevery(6)  !< `every` fields.
      integer(I4P)                         :: pindex     !< Dataset, negative for all.
      integer(I4P)                         :: n          !< Rows.
      integer(I4P)                         :: k          !< Row counter.

      words = ''
      after = ''
      file = ''
      pindex = -1_I4P
      pevery = [1_I4P, 1_I4P, 0_I4P, 0_I4P, -1_I4P, -1_I4P]
      allocate(character(len=0) :: formulas(0))
      i = 2_I4P
      do while (i <= size(tokens, kind=I4P))
         if (tokens(i)%kind == TOKEN_WORD .and. keyword(tokens(i)%text, 'functions', 2_I4P) .and. len(file) == 0) then
            ! three expressions of gray, comma separated
            block
               character(len=:), allocatable :: part(:) !< The three texts.
               integer(I4P)                  :: c       !< Component.
               integer(I4P)                  :: e       !< Last token of one.
               integer(I4P)                  :: width   !< Longest.
               type(token_object)            :: f(3)    !< Texts.

               do c = 1_I4P, 3_I4P
                  i = i + 1_I4P
                  if (c > 1_I4P) then
                     if (i <= size(tokens, kind=I4P)) then
                        if (tokens(i)%kind /= TOKEN_COMMA) i = size(tokens, kind=I4P) + 1_I4P
                     endif
                     i = i + 1_I4P
                  endif
                  if (i > size(tokens, kind=I4P)) then
                     call fail('set palette: functions R, G, B expected (expressions of gray)', iostat, iomsg)
                     return
                  endif
                  e = expression_end(tokens, i)
                  f(c)%text = expression_source(tokens(i:e))
                  i = e
               enddo
               width = max(len(f(1)%text), len(f(2)%text), len(f(3)%text))
               allocate(character(len=width) :: part(3))
               do c = 1_I4P, 3_I4P
                  part(c) = f(c)%text
               enddo
               call move_alloc(part, formulas)
            endblock
         elseif (tokens(i)%kind == TOKEN_WORD .and. tokens(i)%text == 'file' .and. len(file) == 0) then
            if (i == size(tokens, kind=I4P)) then
               call fail('set palette: file needs a file name', iostat, iomsg)
               return
            endif
            i = i + 1_I4P
            file = tokens(i)%text
            if (len(file) == 0) then
               call fail('set palette: file needs a file name', iostat, iomsg)
               return
            endif
            do while (i < size(tokens, kind=I4P))
               word = tokens(i + 1_I4P)%text
               if (keyword(word, 'using', 1_I4P)) then
                  i = i + 1_I4P
                  if (.not. next_word(tokens, i, word, iostat, iomsg)) return
                  call parse_using(word, pfields, iostat, iomsg, self%figure%panels(self%figure%current)%degrees, &
                                   self%symbols, host=self)
                  if (iostat /= 0_I4P) return
               elseif (keyword(word, 'index', 1_I4P)) then
                  i = i + 1_I4P
                  if (.not. next_integer(tokens, i, pindex, iostat, iomsg)) return
               elseif (keyword(word, 'every', 2_I4P)) then
                  i = i + 1_I4P
                  if (.not. next_word(tokens, i, word, iostat, iomsg)) return
                  call parse_every(word, pevery, iostat, iomsg, self%symbols, host=self)
                  if (iostat /= 0_I4P) return
               else
                  exit
               endif
            enddo
         elseif (len(file) == 0) then
            words = words//' '//tokens(i)%text
         else
            after = after//' '//tokens(i)%text
         endif
         i = i + 1_I4P
      enddo
      probe = self%figure%panels(self%figure%current)%palette
      ! no words reset the palette, unless a file follows: then they only modify it, as gnuplot
      bad = ''
      if (len(file) == 0 .or. len_trim(words) > 0) call palette_words(words, probe, bad)
      if (len(bad) > 0) then
         call fail('set palette: unsupported option "'//bad//'"', iostat, iomsg)
         return
      endif
      if (size(formulas) == 3) then
         ! the functions sampled into a gradient, the words (model, negative, ...) kept
         block
            type(expression_object) :: fe(3)       !< Compiled functions.
            real(R8P)               :: grays(1025) !< Gray levels.
            real(R8P)               :: comps(3, 1025) !< Components.
            integer(I4P)            :: c           !< Component.
            integer(I4P)            :: g           !< Level.

            do c = 1_I4P, 3_I4P
               call fe(c)%compile(trim(formulas(c)), iostat, iomsg, variable='gray', &
                                  degrees=self%figure%panels(self%figure%current)%degrees, symbols=self%symbols)
               if (iostat /= 0_I4P) then
                  iomsg = 'set palette functions: '//iomsg
                  return
               endif
            enddo
            do g = 1_I4P, 1025_I4P
               grays(g) = real(g - 1_I4P, R8P) / 1024.0_R8P
               do c = 1_I4P, 3_I4P
                  comps(c, g) = fe(c)%value_at(grays(g), host=self)
                  if (comps(c, g) /= comps(c, g)) then
                     call fail('set palette functions: undefined at gray = '//gnuplot_real(grays(g)), iostat, iomsg)
                     return
                  endif
               enddo
            enddo
            call palette_gradient(probe, grays, comps, bad)
            if (len(bad) > 0) then
               call fail('set palette functions: '//bad, iostat, iomsg)
               return
            endif
            self%figure%panels(self%figure%current)%palette = probe
         endblock
         return
      endif
      if (len(file) == 0) then
         call self%figure%set_palette(words)
         return
      endif
      if (allocated(pfields)) then
         ! the cell texts kept for a field reading them (`rgbcolor(strcol(2))`)
         call load_data(self, pdata, file, iostat, iomsg, keep_text=any(pfields%uses_text()))
      else
         call load_data(self, pdata, file, iostat, iomsg)
      endif
      if (iostat /= 0_I4P) then
         iomsg = 'set palette file: '//iomsg
         return
      endif
      call register_file(self, file)
      if (.not. allocated(pfields)) then
         ! gnuplot's default: gray:r:g:b if the rows have a 4th column, else r:g:b
         pfields = plain_columns([1_I4P, 2_I4P, 3_I4P, 4_I4P])
         call pdata%table(pfields, pindex, pevery, rows, header=self%column_headers, host=self)
         ! rows without a 4th column are skipped (gnuplot): none left means r:g:b
         if (size(rows, 1) == 0) then
            pfields = plain_columns([1_I4P, 2_I4P, 3_I4P])
         elseif (all(rows(:, 4) /= rows(:, 4))) then
            pfields = plain_columns([1_I4P, 2_I4P, 3_I4P])
         endif
      endif
      if (size(pfields) < 2 .or. size(pfields) > 4) then
         call fail('set palette file: using needs r:g:b, gray:r:g:b or gray:rgb', iostat, iomsg)
         return
      endif
      ! `set datafile columnheaders`: the first row a header, as gnuplot's df_open of the palette file
      call pdata%table(pfields, pindex, pevery, rows, header=self%column_headers, host=self)
      n = size(rows, 1, kind=I4P)
      if (n == 0_I4P) then
         call fail('set palette file: no colors in "'//file//'"', iostat, iomsg)
         return
      endif
      do k = 1_I4P, n
         if (any(rows(k, :) /= rows(k, :))) then
            call fail('set palette file: bad data in "'//file//'" (a number in every column, no blank line)', &
                      iostat, iomsg)
            return
         endif
      enddo
      if (size(pfields) == 4) then
         pos = rows(:, 1)
         call palette_gradient(probe, pos, transpose(rows(:, 2:4)), bad)
      elseif (size(pfields) == 2) then
         ! gray:rgb, the 24-bit RGB packed (gnuplot's `using 1:(rgbcolor(strcol(2)))`)
         pos = rows(:, 1)
         block
            real(R8P), allocatable :: rgb(:,:) !< Channels 0..1 (3, row).
            integer(I8P)           :: packed   !< Packed RGB.

            allocate(rgb(3, n))
            do k = 1_I4P, n
               packed = int(rows(k, 2), I8P)
               rgb(:, k) = real([ibits(packed, 16, 8), ibits(packed, 8, 8), ibits(packed, 0, 8)], R8P) / 255.0_R8P
            enddo
            call palette_gradient(probe, pos, rgb, bad)
         endblock
      else
         pos = [(real(k, R8P), k = 0_I4P, n - 1_I4P)]
         call palette_gradient(probe, pos, transpose(rows(:, 1:3)), bad)
      endif
      if (len(bad) > 0) then
         call fail('set palette file: "'//file//'": '//bad, iostat, iomsg)
         return
      endif
      if (len_trim(after) > 0) call palette_words(after, probe, bad)
      if (len(bad) > 0) then
         call fail('set palette: unsupported option "'//bad//'"', iostat, iomsg)
         return
      endif
      self%figure%panels(self%figure%current)%palette = probe
      endsubroutine palette_option

      subroutine boxwidth_option
      !< `set boxwidth [W] [absolute|relative]`: no width restores the default, boxes touching.
      real(R8P), allocatable :: width    !< Width.
      logical                :: relative !< Relative width.
      real(R8P)              :: v        !< Parsed number.

      relative = .false.
      do i = 2_I4P, size(tokens, kind=I4P)
         if (keyword(tokens(i)%text, 'absolute', 1_I4P)) then
            relative = .false.
         elseif (keyword(tokens(i)%text, 'relative', 1_I4P)) then
            relative = .true.
         elseif (i == 2_I4P .and. to_number(tokens(i)%text, v)) then
            if (v < 0.0_R8P) then
               call fail('set boxwidth: the width must not be negative', iostat, iomsg)
               return
            endif
            width = v
         else
            call fail('set boxwidth: unsupported option "'//tokens(i)%text//'" (W [absolute|relative] expected)', &
                      iostat, iomsg)
            return
         endif
      enddo
      call self%figure%set_boxwidth(width, relative)
      endsubroutine boxwidth_option

      subroutine readout_option
      !< `set readout [on|off] [left|right|center] [top|bottom|center] [horizontal|vertical] [opaque|noopaque]
      !< [size H]`, a foresight extension.
      character(len=:), allocatable :: words  !< Position words.
      logical                       :: on     !< Readouts on.
      logical, allocatable          :: opaque !< Window, unallocated if not given.
      real(R8P), allocatable        :: digits !< Digit height, unallocated if not given.
      real(R8P)                     :: v      !< Parsed number.

      on = .true.
      words = ''
      i = 2_I4P
      do while (i <= size(tokens, kind=I4P))
         select case (tokens(i)%text)
         case ('on')
            on = .true.
         case ('off')
            on = .false.
         case ('opaque')
            opaque = .true.
         case ('noopaque')
            opaque = .false.
         case ('size')
            i = i + 1_I4P
            if (i > size(tokens, kind=I4P)) then
               call fail('set readout: size needs a digit height [px]', iostat, iomsg)
               return
            endif
            if (.not. to_number(tokens(i)%text, v)) then
               call fail('set readout: size needs a digit height [px], found "'//tokens(i)%text//'"', iostat, iomsg)
               return
            endif
            if (v < 0.0_R8P) then
               call fail('set readout: size must not be negative', iostat, iomsg)
               return
            endif
            digits = v
         case ('left', 'right', 'center', 'top', 'bottom', 'horizontal', 'horiz', 'vertical', 'vert')
            words = words//' '//tokens(i)%text
         case default
            call fail('set readout: unsupported option "'//tokens(i)%text//'" (supported: on, off, left, right, '// &
                      'center, top, bottom, horizontal, vertical, opaque, noopaque, size H)', iostat, iomsg)
            return
         endselect
         i = i + 1_I4P
      enddo
      call self%figure%set_readout(on, position=words, opaque=opaque, size=digits)
      endsubroutine readout_option

      subroutine datafile_option
      !< `set datafile separator [whitespace|tab|comma|"chars"]` (no argument restores whitespace), `set datafile
      !< missing ["string"|NaN]` (a point reading that cell is left out, the line not broken; none without argument),
      !< `set datafile commentschars ["chars"]` (`#` without argument), as gnuplot.
      if (size(tokens) < 2) then
         call fail('set datafile: separator, missing or commentschars is expected', iostat, iomsg)
         return
      endif
      if (tokens(2)%kind == TOKEN_WORD .and. keyword(tokens(2)%text, 'missing', 3_I4P)) then
         if (size(tokens) > 3) then
            call fail('set datafile missing: one "string" (or NaN) is expected', iostat, iomsg)
         elseif (size(tokens) == 2) then
            self%missing = ''
         elseif (tokens(3)%kind == TOKEN_STRING .or. tokens(3)%text == 'NaN') then
            self%missing = trim(adjustl(tokens(3)%text))
         else
            call fail('set datafile missing: a "string" (or NaN) is expected, found "'//tokens(3)%text//'"', iostat, &
                      iomsg)
         endif
         return
      endif
      if (tokens(2)%kind == TOKEN_WORD .and. keyword(tokens(2)%text, 'commentschars', 3_I4P)) then
         if (size(tokens) > 3) then
            call fail('set datafile commentschars: one "string" of characters is expected', iostat, iomsg)
         elseif (size(tokens) == 2) then
            self%comments = '#'
         elseif (tokens(3)%kind == TOKEN_STRING) then
            self%comments = tokens(3)%text
         else
            call fail('set datafile commentschars: a "string" of characters is expected, found "'//tokens(3)%text// &
                      '"', iostat, iomsg)
         endif
         return
      endif
      if (.not. keyword(tokens(2)%text, 'separator', 3_I4P) .or. tokens(2)%kind /= TOKEN_WORD) then
         call fail('set datafile: unsupported option "'//tokens(2)%text//'" (separator, missing and commentschars '// &
                   'are)', iostat, iomsg)
         return
      endif
      if (size(tokens) > 3) then
         call fail('set datafile separator: one of whitespace, tab, comma or "characters" is expected', iostat, iomsg)
         return
      endif
      if (size(tokens) == 2) then
         self%separator = ''
      elseif (tokens(3)%kind == TOKEN_STRING .and. tokens(3)%quote == "'" .and. tokens(3)%text == '\t') then
         ! gnuplot takes the single-quoted '\t' (no escapes there) as the tab too
         self%separator = achar(9)
      elseif (tokens(3)%kind == TOKEN_STRING) then
         ! "" is whitespace, as no argument
         self%separator = tokens(3)%text
      elseif (keyword(tokens(3)%text, 'whitespace', 5_I4P)) then
         self%separator = ''
      elseif (tokens(3)%text == 'tab') then
         self%separator = achar(9)
      elseif (tokens(3)%text == 'comma') then
         self%separator = ','
      else
         call fail('set datafile separator: one of whitespace, tab, comma or "characters" is expected, found "'// &
                   tokens(3)%text//'"', iostat, iomsg)
      endif
      endsubroutine datafile_option

      subroutine samples_option(store)
      !< `set samples N[,M]` (`store`) and `set isosamples N[,M]`: N function samples, M (for surfaces) checked and
      !< ignored; N and M expressions truncated to integers, as gnuplot's.
      logical, intent(in) :: store !< `set samples`, else checked only.
      integer(I4P)        :: n     !< Samples.
      integer(I4P)        :: m     !< Second sampling rate.

      i = 2_I4P
      if (.not. integer_expression(tokens, n)) return
      m = n
      if (size(tokens, kind=I4P) > i) then
         i = i + 1_I4P
         if (tokens(i)%kind /= TOKEN_COMMA) then
            call fail('set '//option//': N or N,M expected', iostat, iomsg)
            return
         endif
         i = i + 1_I4P
         if (.not. integer_expression(tokens, m)) return
         if (.not. no_more(tokens, i + 1_I4P, iostat, iomsg)) return
      endif
      if (n < 2_I4P .or. m < 2_I4P) then
         call fail('set '//option//': the sampling rate must be > 1', iostat, iomsg)
         return
      endif
      if (store) then
         self%samples = n
         self%samples2 = m
      else
         self%isosamples1 = n
         self%isosamples = m
      endif
      endsubroutine samples_option

      function integer_expression(toks, n) result(ok)
      !< The expression from token `i` (left on its last token) truncated to an integer, as gnuplot's int_expression.
      type(token_object), intent(in)  :: toks(:) !< Command tokens.
      integer(I4P),       intent(out) :: n       !< Value.
      logical                         :: ok      !< Success.
      real(R8P)                       :: v       !< Value, real.

      n = 0_I4P
      ok = i <= size(toks, kind=I4P)
      if (.not. ok) then
         call fail('set '//option//': a number is expected', iostat, iomsg)
         return
      endif
      last = expression_end(toks, i)
      call self%symbols%constant(expression_source(toks(i:last)), v, iostat, iomsg, &
                                 degrees=self%figure%panels(self%figure%current)%degrees, host=self)
      ok = iostat == 0_I4P
      if (.not. ok) then
         iomsg = 'set '//option//': '//iomsg
         return
      endif
      ok = abs(v) < 2.0e9_R8P
      if (.not. ok) then
         call fail('set '//option//': the sampling rate is too large', iostat, iomsg)
         return
      endif
      n = int(v, I4P)
      i = last
      endfunction integer_expression

      subroutine style_option
      !< `set style data|function STYLE [filledcurves options]`, `set style line N [lc ...] [lt N] [lw W] [dt N] [ps S]`.
      type(line_style_object) :: style !< New line style.
      character(len=:), allocatable :: with !< Style name.
      character(len=:), allocatable :: curve_text !< Filledcurves options of `set style data|function`.
      integer(I4P) :: s !< Counter.

      if (size(tokens) >= 2) then
         if (keyword(tokens(2)%text, 'watchpoints', 5_I4P)) then
            ! gnuplot 6.0's `set style watchpoint nolabels | labels [default | label options]`
            if (size(tokens) >= 3) then
               if (keyword(tokens(3)%text, 'nolabels', 5_I4P)) then
                  self%watch_labels = .false.
                  return
               elseif (keyword(tokens(3)%text, 'labels', 5_I4P)) then
                  self%watch_labels = .true.
                  self%watch_label_options = ''
                  do s = 4_I4P, size(tokens, kind=I4P)
                     if (s == 4_I4P .and. tokens(s)%text == 'default') exit
                     if (tokens(s)%kind == TOKEN_STRING) then
                        self%watch_label_options = self%watch_label_options//' "'//tokens(s)%text//'"'
                     else
                        self%watch_label_options = self%watch_label_options//' '//tokens(s)%text
                     endif
                  enddo
                  return
               endif
            endif
            call fail("set style watchpoint: labels [options] or nolabels expected", iostat, iomsg)
            return
         elseif (keyword(tokens(2)%text, 'arrow', 3_I4P) .or. keyword(tokens(2)%text, 'rectangle', 4_I4P)) then
            ! the words of set arrow or set object: the style kept, not drawn
            block
               type(token_object), allocatable :: words(:) !< `arrowstyle|rectanglestyle` and the words.

               words = tokens(2:)
               words(1)%text = merge('arrowstyle    ', 'rectanglestyle', keyword(tokens(2)%text, 'arrow', 3_I4P))
               words(1)%text = trim(words(1)%text)
               call annotation_option(self, words, iostat, iomsg)
            endblock
            return
         elseif (keyword(tokens(2)%text, 'data', 1_I4P)) then
            if (size(tokens) < 3) then
               call fail('set style data: one style is expected', iostat, iomsg)
               return
            endif
            with = canonical_style(tokens(3)%text)
            if (len(with) == 0) then
               call fail('set style data: unsupported style "'//tokens(3)%text//'"', iostat, iomsg)
               return
            endif
            if (.not. style_curve(tokens, 'data', with, curve_text)) return
            self%data_style = with
            self%data_curve = curve_text
            return
         elseif (keyword(tokens(2)%text, 'spiderplot', 6_I4P)) then
            block
               type(style_object)            :: probe !< Style the words are tried on.
               character(len=:), allocatable :: words !< Option words.
               character(len=:), allocatable :: bad   !< Problem.

               words = ''
               do s = 3_I4P, size(tokens, kind=I4P)
                  if (tokens(s)%kind == TOKEN_STRING) then
                     words = words//' "'//tokens(s)%text//'"'
                  else
                     words = words//' '//tokens(s)%text
                  endif
               enddo
               associate(panel => self%figure%panels(self%figure%current))
                  probe = panel%spider_style
               endassociate
               call spider_words(words, probe, bad)
               if (len(bad) > 0) then
                  call fail('set style spiderplot: '//bad, iostat, iomsg)
                  return
               endif
               call self%figure%set_style_spiderplot(words)
            endblock
            return
         elseif (tokens(2)%text == 'boxplot') then
            block
               type(boxplot_style)           :: probe !< Style the words are tried on.
               character(len=:), allocatable :: words !< Option words.
               character(len=:), allocatable :: bad   !< Problem.

               words = ''
               do s = 3_I4P, size(tokens, kind=I4P)
                  words = words//' '//tokens(s)%text
               enddo
               associate(panel => self%figure%panels(self%figure%current))
                  probe = panel%boxplot
               endassociate
               call boxplot_words(words, probe, bad)
               if (len(bad) > 0) then
                  call fail('set style boxplot: '//bad, iostat, iomsg)
                  return
               endif
               call self%figure%set_style_boxplot(words)
            endblock
            return
         elseif (keyword(tokens(2)%text, 'histogram', 4_I4P)) then
            block
               character(len=13)      :: mode  !< Layout.
               real(R8P), allocatable :: gap   !< Cluster gap.
               real(R8P), allocatable :: width !< Error bar width.
               real(R8P)              :: v     !< Number.

               mode = 'clustered'
               s = 3_I4P
               do while (s <= size(tokens, kind=I4P))
                  if (keyword(tokens(s)%text, 'clustered', 7_I4P)) then
                     mode = 'clustered'
                  elseif (keyword(tokens(s)%text, 'rowstacked', 4_I4P)) then
                     mode = 'rowstacked'
                  elseif (keyword(tokens(s)%text, 'columnstacked', 7_I4P)) then
                     mode = 'columnstacked'
                  elseif (keyword(tokens(s)%text, 'errorbars', 5_I4P)) then
                     mode = 'errorbars'
                  elseif (is_word(tokens(s)%text, 'keyseparators nokeyseparators')) then
                     ! foresight draws no blank key row between the groups: nokeyseparators is its look
                     continue
                  elseif (tokens(s)%text == 'title') then
                     call histogram_title(tokens, s)
                     if (iostat /= 0_I4P) return
                  elseif (tokens(s)%text == 'gap' .or. is_word(tokens(s)%text, 'lw linewidth')) then
                     s = s + 1_I4P
                     if (s > size(tokens, kind=I4P)) then
                        call fail('set style histogram: '//tokens(s - 1_I4P)%text//' needs a number', iostat, iomsg)
                        return
                     endif
                     if (.not. to_number(tokens(s)%text, v)) then
                        call fail('set style histogram: '//tokens(s - 1_I4P)%text//' needs a number', iostat, iomsg)
                        return
                     endif
                     if (tokens(s - 1_I4P)%text == 'gap') then
                        if (v < 0.0_R8P) then
                           call fail('set style histogram: the gap must not be negative', iostat, iomsg)
                           return
                        endif
                        gap = v
                     else
                        if (.not. (v > 0.0_R8P)) then
                           call fail('set style histogram: the line width must be positive', iostat, iomsg)
                           return
                        endif
                        width = v
                     endif
                  else
                     call fail('set style histogram: unsupported option "'//tokens(s)%text//'" (clustered [gap G], '// &
                               'errorbars [gap G] [lw W], rowstacked, columnstacked, title [tc C] [offset X,Y] '// &
                               '[font F], [no]keyseparators are supported)', iostat, iomsg)
                     return
                  endif
                  s = s + 1_I4P
               enddo
               if (allocated(width) .and. trim(mode) /= 'errorbars') then
                  call fail('set style histogram: lw applies to errorbars', iostat, iomsg)
                  return
               endif
               call self%figure%set_style_histogram(trim(mode), gap, width)
            endblock
            return
         elseif (keyword(tokens(2)%text, 'fill', 2_I4P)) then
            block
               type(style_object)            :: probe !< Style the words are tried on.
               character(len=:), allocatable :: words !< Fill style words.
               character(len=:), allocatable :: bad   !< Unknown word.

               words = ''
               do s = 3_I4P, size(tokens, kind=I4P)
                  words = words//' '//tokens(s)%text
               enddo
               call fill_style(words, probe, bad)
               if (len(bad) > 0) then
                  call fail('set style fill: unsupported option "'//bad//'"', iostat, iomsg)
                  return
               endif
               call self%figure%set_style_fill(words)
            endblock
            return
         elseif (keyword(tokens(2)%text, 'function', 1_I4P)) then
            if (size(tokens) < 3) then
               call fail('set style function: one style is expected', iostat, iomsg)
               return
            endif
            with = canonical_style(tokens(3)%text)
            if (len(with) == 0) then
               call fail('set style function: unsupported style "'//tokens(3)%text//'"', iostat, iomsg)
               return
            endif
            if (.not. function_drawable(with)) then
               call fail('set style function: '//with//' is not usable for function plots ('//FUNCTION_STYLES// &
                         ' are)', iostat, iomsg)
               return
            endif
            if (.not. style_curve(tokens, 'function', with, curve_text)) return
            self%function_style = with
            self%function_curve = curve_text
            return
         elseif (keyword(tokens(2)%text, 'line', 1_I4P)) then
            i = 2_I4P
            if (.not. next_integer(tokens, i, style%id, iostat, iomsg)) return
            if (style%id < 1_I4P) then
               call fail('set style line: the style number must be positive', iostat, iomsg)
               return
            endif
            i = i + 1_I4P
            do while (i <= size(tokens, kind=I4P))
               if (.not. is_line_option(tokens(i)%text)) then
                  call fail('set style line: unsupported option "'//tokens(i)%text//'"', iostat, iomsg)
                  return
               endif
               if (.not. line_option(tokens, i, style, iostat, iomsg, &
                                     self%figure%panels(self%figure%current)%linecolors, dash_patterns=self%figure%dashes)) then
                  iomsg = 'set style line: '//iomsg
                  return
               endif
               i = i + 1_I4P
            enddo
            do s = 1_I4P, size(self%line_styles, kind=I4P)
               if (self%line_styles(s)%id == style%id) then
                  self%line_styles(s) = style
                  return
               endif
            enddo
            call push(self%line_styles, style)
            return
         endif
      endif
      if (size(tokens) >= 2) then
         if (keyword(tokens(2)%text, 'textbox', 4_I4P)) then
            ! `set style textbox [N] [opaque|transparent] [fc C] [border [lc C] [lw W]|noborder] [margins X,Y]
            ! [linewidth W]`: gnuplot's svg terminal draws the background of a boxed text when the style is opaque or
            ! has a border, without border nor margins (their values are read)
            block
               integer(I4P) :: n        !< Style number.
               logical      :: opaque   !< opaque given last.
               logical      :: noborder !< noborder given last.
               integer(I4P) :: k        !< Token counter.

               n = 0_I4P
               k = 3_I4P
               if (k <= size(tokens, kind=I4P)) then
                  if (verify(tokens(k)%text, '0123456789') == 0) then
                     read(tokens(k)%text, *) n
                     k = k + 1_I4P
                  endif
               endif
               if (n > 3_I4P) then
                  call fail('set style textbox: the styles are 0 to 3', iostat, iomsg)
                  return
               endif
               opaque = .false.
               noborder = .false.
               do while (k <= size(tokens, kind=I4P))
                  select case (tokens(k)%text)
                  case ('opaque')
                     opaque = .true.
                  case ('transparent')
                     opaque = .false.
                  case ('noborder')
                     noborder = .true.
                  case ('border')
                     noborder = .false.
                  case ('fc', 'fillcolor', 'lc', 'linecolor', 'lt', 'linetype', 'lw', 'linewidth', 'margins', 'margin')
                     ! a value follows (a color, a width, X,Y): read and not drawn by the svg
                     if (tokens(k)%text(1:min(6, len(tokens(k)%text))) == 'margin') then
                        k = k + 1_I4P
                        if (k < size(tokens, kind=I4P)) then
                           if (tokens(k + 1_I4P)%kind == TOKEN_COMMA) k = k + 2_I4P
                        endif
                     else
                        k = k + 1_I4P
                        if (k <= size(tokens, kind=I4P)) then
                           if (is_word(tokens(k)%text, 'rgb rgbcolor')) k = k + 1_I4P
                        endif
                     endif
                  case default
                     call fail('set style textbox: unsupported option "'//tokens(k)%text//'" (opaque, transparent, '// &
                               'fc, border, noborder, lc, lw, margins)', iostat, iomsg)
                     return
                  endselect
                  k = k + 1_I4P
               enddo
               self%textbox_drawn(n) = opaque .or. .not. noborder
            endblock
            return
         endif
      endif
      call fail('set style: only "data STYLE", "function STYLE", "line N ...", "fill ...", "histogram ..." and '// &
                '"textbox ..." are supported', iostat, iomsg)
      endsubroutine style_option

      function style_curve(toks, kind, with, curve_text) result(ok)
      !< The options after the style `with` of `set style data|function` (`kind`): filledcurves' only (as gnuplot),
      !< checked and kept as `curve_text`.
      type(token_object),            intent(in)  :: toks(:)    !< Command tokens.
      character(len=*),              intent(in)  :: kind       !< `data` or `function`.
      character(len=*),              intent(in)  :: with       !< Style.
      character(len=:), allocatable, intent(out) :: curve_text !< Options.
      logical                       :: ok    !< Success.
      character(len=:), allocatable :: curve !< Option words.
      character(len=:), allocatable :: bad   !< Problem.
      real(R8P),        allocatable :: base  !< Base line.
      integer(I4P)                  :: t     !< Token counter.

      ok = .false.
      curve_text = ''
      do t = 4_I4P, size(toks, kind=I4P)
         if (toks(t)%kind == TOKEN_COMMA) then
            curve_text = curve_text//','
         elseif (t > 4_I4P .and. toks(t - 1_I4P)%kind == TOKEN_COMMA) then
            curve_text = curve_text//toks(t)%text
         else
            curve_text = curve_text//' '//toks(t)%text
         endif
      enddo
      curve_text = trim(adjustl(curve_text))
      if (len(curve_text) > 0 .and. with /= 'filledcurves') then
         call fail('set style '//kind//': options apply to filledcurves only, as gnuplot', iostat, iomsg)
         return
      endif
      call filled_options(curve_text, curve, base, bad)
      if (len(bad) > 0) then
         call fail('set style '//kind//': filledcurves '//bad, iostat, iomsg)
         return
      endif
      ok = .true.
      endfunction style_curve
   endsubroutine set_style_command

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
endmodule foresight_script_set_style
