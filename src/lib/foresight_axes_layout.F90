!< foresight_axes_layout, 2D axis setup, margins, frame, grid, key, readouts and colorbox.
module foresight_axes_layout
!< foresight_axes_layout, 2D axis setup, margins, frame, grid, key, readouts and colorbox.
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
use foresight_enhanced, only : has_markup, markup_literal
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

use foresight_axes_state

implicit none
private
public :: draw_group_titles
public :: draw_frame
public :: draw_grid
public :: draw_zero_axes
public :: draw_key
public :: key_sample_marks
public :: draw_titles_at
public :: draw_readouts
public :: key_layout
public :: panel_boundary
public :: place_plot_area
public :: draw_colorbox
public :: setup_axes
public :: linked_axis
public :: nonlinear_axis
public :: chart_key_width
public :: chart_key

contains
   subroutine draw_group_titles(self, backend, left, right, baseline, font_size)
   !< The title of each histogram group centred under its bars (the middle of its rows, or stacks), on `baseline`,
   !< moved by `hist_title_offset` (gnuplot's characters: 0.7 of the font size wide, 1.5 high), in
   !< `hist_title_color`.
   class(axes_state),    intent(in)    :: self     !< Panel.
   class(backend_object), intent(inout) :: backend  !< Output device.
   real(R8P),             intent(in)    :: left     !< Plot area left [px].
   real(R8P),             intent(in)    :: right    !< Plot area right [px].
   real(R8P),             intent(in)    :: baseline !< Text baseline [px].
   real(R8P),             intent(in)    :: font_size !< Font size [px].
   real(R8P)                            :: lo       !< First row of the group.
   real(R8P)                            :: hi       !< Last row of the group.
   real(R8P)                            :: u        !< Unit abscissa of the group centre.
   integer(I4P)                         :: s        !< Series counter.
   integer(I4P)                         :: t        !< Series of the same group.

   call backend%begin_group('fs-groups')
   do s = 1_I4P, size(self%series, kind=I4P)
      if (self%series(s)%style%with /= WITH_HISTOGRAMS) cycle
      ! the first series of its group
      if (any([(self%series(t)%style%with == WITH_HISTOGRAMS .and. &
                self%series(t)%hist_group == self%series(s)%hist_group, t = 1_I4P, s - 1_I4P)])) cycle
      if (len(self%series(s)%hist_title) == 0) cycle
      lo = huge(1.0_R8P)
      hi = -huge(1.0_R8P)
      do t = s, size(self%series, kind=I4P)
         if (self%series(t)%style%with /= WITH_HISTOGRAMS) cycle
         if (self%series(t)%hist_group /= self%series(s)%hist_group) cycle
         lo = min(lo, minval(self%series(t)%x, mask=ieee_is_finite(self%series(t)%x)))
         hi = max(hi, maxval(self%series(t)%x, mask=ieee_is_finite(self%series(t)%x)))
      enddo
      if (.not. (lo <= hi)) cycle
      u = self%xaxis%to_unit(0.5_R8P * (lo + hi))
      if (u < 0.0_R8P .or. u > 1.0_R8P) cycle
      backend%boxed = self%hist_title_boxed
      backend%font = self%hist_title_font
      if (allocated(self%hist_title_color)) then
         call backend%text(left + u * (right - left) + CHAR_WIDTH * font_size * self%hist_title_offset(1), &
                           baseline - CHAR_HEIGHT * font_size * self%hist_title_offset(2), self%series(s)%hist_title, 'middle', &
                           color=self%hist_title_color)
      else
         call backend%text(left + u * (right - left) + CHAR_WIDTH * font_size * self%hist_title_offset(1), &
                           baseline - CHAR_HEIGHT * font_size * self%hist_title_offset(2), self%series(s)%hist_title, 'middle')
      endif
      backend%boxed = .false.
      backend%font = font_object()
   enddo
   call backend%end_group
   endsubroutine draw_group_titles


   subroutine draw_frame(self, backend, area, x0, y0, x1, font_size)
   !< Draw border, ticks (mirrored if so set), tick labels, axis labels and title.
   class(axes_state),    intent(in)    :: self      !< Panel.
   class(backend_object), intent(inout) :: backend   !< Output device.
   real(R8P),             intent(in)    :: area(4)   !< Plot area: left, right, top, bottom [px].
   real(R8P),             intent(in)    :: x0        !< Box left side [px].
   real(R8P),             intent(in)    :: y0        !< Box top side [px].
   real(R8P),             intent(in)    :: x1        !< Box right side [px].
   real(R8P),             intent(in)    :: font_size !< Font size [px].
   real(R8P)                            :: p         !< Tick position [px].
   real(R8P)                            :: length    !< Tick length [px].
   real(R8P)                            :: angle     !< x label angle drawn [deg].
   real(R8P)                            :: shift     !< x labels moved down by outward ticks [px].
   real(R8P)                            :: depth     !< Room of the x tick labels below the border [px].
   real(R8P)                            :: label_y   !< Baseline of the x2 label [px].
   real(R8P)                            :: rise(2)   !< Lowest and highest page ordinates of a rotated x2 label from its
                                                     !< anchor [px].
   real(R8P)                            :: title_y   !< Baseline of the title [px].
   real(R8P)                            :: title_px  !< Size of the title [px].
   real(R8P)                            :: title_step !< Distance between the title's lines [px].
   real(R8P)                            :: ax        !< Label anchor abscissa [px].
   real(R8P)                            :: ay        !< Label anchor ordinate [px].
   character(len=6)                     :: text_anchor !< Text anchor of a rotated y label.
   real(R8P)                            :: extent(3) !< Rotated x labels extent [px].
   integer(I4P)                         :: t         !< Tick counter.
   character(len=:), allocatable        :: bcolor    !< Border color.
   type(style_object)                   :: bline     !< Border line.
   real(R8P)                            :: base      !< Line of the ticks: the border, or the zero axis [px].
   real(R8P)                            :: span(2)   !< Ends of a border side limited to the data range [px].
   logical                              :: limited   !< A border side limited to the data range.
   logical                              :: gnuplot_rules !< Texts at gnuplot's places (a vector device, no map view).
   type(boundary_object)                :: b         !< gnuplot's boundary.
   real(R8P)                            :: chv(2)    !< A character's width and height [px] (offset units).
   real(R8P)                            :: lx, ly    !< An axis label's first line centre [px].
   real(R8P)                            :: lpx       !< Its font size [px].

   gnuplot_rules = .not. (backend%row_height() > 0.0_R8P .or. (self%three_d .and. self%view3d%map))
   chv = [CHAR_WIDTH * font_size, CHAR_HEIGHT * font_size]
   if (gnuplot_rules) b = panel_boundary(self, backend, font_size)
   angle = 0.0_R8P
   if (backend%rotates_text()) angle = self%xaxis%tics%rotate
   shift = out_shift(self%xaxis%tics)
   associate(left => area(1), right => area(2), top => area(3), bottom => area(4))
      ! the border's line (gnuplot `set border ... lc lw dt`), the frame color by default
      bcolor = FRAME_COLOR
      if (allocated(self%border_lc)) bcolor = self%border_lc
      bline%dashtype = self%border_dt
      bline%linewidth = self%border_lw
      ! a side of an axis whose ticks are range limited spans its data only (gnuplot `rangelimited`)
      limited = limits(self%xaxis) .or. limits(self%yaxis)
      if (self%x2_active) limited = limited .or. limits(self%x2axis)
      if (self%y2_active) limited = limited .or. limits(self%y2axis)
      if (iand(self%border, 15_I4P) == 15_I4P .and. self%border_dt == 1_I4P .and. .not. limited) then
         call backend%rect(left, top, right - left, bottom - top, bcolor, 'none', self%border_lw)
      else
         span = [left, right]
         if (limits(self%xaxis)) span = horizontal_span(self%xaxis)
         if (btest(self%border, 0)) call backend%polyline(span, [bottom, bottom], bcolor, self%border_lw, &
                                                          bline%dasharray(self%dashes))
         span = [bottom, top]
         if (limits(self%yaxis)) span = vertical_span(self%yaxis)
         if (btest(self%border, 1)) call backend%polyline([left, left], span, bcolor, self%border_lw, &
                                                          bline%dasharray(self%dashes))
         span = [left, right]
         if (self%x2_active) then
            if (limits(self%x2axis)) span = horizontal_span(self%x2axis)
         endif
         if (btest(self%border, 2)) call backend%polyline(span, [top, top], bcolor, self%border_lw, &
                                                          bline%dasharray(self%dashes))
         span = [bottom, top]
         if (self%y2_active) then
            if (limits(self%y2axis)) span = vertical_span(self%y2axis)
         endif
         if (btest(self%border, 3)) call backend%polyline([right, right], span, bcolor, self%border_lw, &
                                                          bline%dasharray(self%dashes))
      endif
      call backend%begin_group('fs-xticks')
      ! on the x axis (y = 0) with `set xtics axis`, not mirrored
      base = bottom
      if (on_zero(self%xaxis%tics, self%yaxis)) base = bottom - self%yaxis%to_unit(0.0_R8P) * (bottom - top)
      do t = 1_I4P, size(self%xaxis%ticks, kind=I4P)
         if (.not. within(self%xaxis, self%xaxis%ticks(t)%value)) cycle
         p = left + self%xaxis%to_unit(self%xaxis%ticks(t)%value) * (right - left)
         length = tick_length(self%xaxis%tics, self%xaxis%ticks(t)%major)
         if (self%xaxis%tics%out) then
            call backend%polyline([p, p], [base, base + length], FRAME_COLOR, 1.0_R8P, '')
            if (self%xaxis%tics%mirror .and. base == bottom) &
               call backend%polyline([p, p], [top, top - length], FRAME_COLOR, 1.0_R8P, '')
         else
            call backend%polyline([p, p], [base, base - length], FRAME_COLOR, 1.0_R8P, '')
            if (self%xaxis%tics%mirror .and. base == bottom) &
               call backend%polyline([p, p], [top, top + length], FRAME_COLOR, 1.0_R8P, '')
         endif
         if (.not. self%xaxis%ticks(t)%major) cycle
         if (angle /= 0.0_R8P) then
            if (gnuplot_rules) then
               ! gnuplot: the glyph band's centre h_char below the ticks (boundary.c xtic_y)
               call rotated_anchor(p, base + shift, angle, font_size, ax, ay, band=b%h)
            else
               call rotated_anchor(p, base + shift, angle, font_size, ax, ay)
            endif
            call tick_label(backend, self%xaxis%tics, font_size, ax, ay, self%xaxis%ticks(t)%label, &
                            trim(self%xaxis%tics%anchor()), self%xaxis%ticks(t)%sup, -angle)
         elseif (self%xaxis%tics%out) then
            backend%font = self%xaxis%tics%font
            block
               character(len=:), allocatable :: text   !< Label written.
               character(len=:), allocatable :: raised !< Superscript written.

               text = self%xaxis%ticks(t)%label
               raised = self%xaxis%ticks(t)%sup
               if (backend%tex) call tex_tick(self%xaxis%tics, text, raised)
               if (gnuplot_rules) then
                  call lines_text(backend, p + label_dx(self%xaxis%tics, font_size), xtic_baseline() + &
                                  label_dy(self%xaxis%tics, font_size), text, raised, xtic_step(), self%xaxis%tics%color)
               else
                  call lines_text(backend, p + label_dx(self%xaxis%tics, font_size), base + shift + GAP + font_size + &
                                  label_dy(self%xaxis%tics, font_size), text, raised, LINE_HEIGHT * font_size, &
                                  self%xaxis%tics%color)
               endif
            endblock
            backend%font = font_object()
         else
            backend%font = self%xaxis%tics%font
            block
               character(len=:), allocatable :: text   !< Label written.
               character(len=:), allocatable :: raised !< Superscript written.

               text = self%xaxis%ticks(t)%label
               raised = self%xaxis%ticks(t)%sup
               if (backend%tex) call tex_tick(self%xaxis%tics, text, raised)
               if (gnuplot_rules) then
                  call lines_text(backend, p + label_dx(self%xaxis%tics, font_size), xtic_baseline() + &
                                  label_dy(self%xaxis%tics, font_size), text, raised, xtic_step(), self%xaxis%tics%color)
               else
                  call lines_text(backend, p + label_dx(self%xaxis%tics, font_size), base + GAP + font_size + &
                                  label_dy(self%xaxis%tics, font_size), text, raised, LINE_HEIGHT * font_size, &
                                  self%xaxis%tics%color)
               endif
            endblock
            backend%font = font_object()
         endif
      enddo
      call backend%end_group
      ! the titles of the histogram groups (gnuplot `newhistogram "title"`), a line below the x tick labels (below their
      ! extent when rotated)
      if (self%group_rows() > 0_I4P) then
         if (self%xaxis%tics%rotate /= 0.0_R8P .and. backend%rotates_text()) then
            block
               real(R8P) :: extent(3) !< Rotated labels extent [px]: below, left, right.

               extent = self%xlabels_extent(backend, font_size)
               call draw_group_titles(self, backend, left, right, bottom + shift + extent(1) + GAP + font_size, font_size)
            endblock
         else
            call draw_group_titles(self, backend, left, right, bottom + shift + GAP + font_size + LINE_HEIGHT * &
                                        font_size * real(label_rows(self%xaxis%ticks), R8P), font_size)
         endif
      endif
      call backend%begin_group('fs-yticks')
      ! on the y axis (x = 0) with `set ytics axis`, not mirrored
      base = left
      if (on_zero(self%yaxis%tics, self%xaxis)) base = left + self%xaxis%to_unit(0.0_R8P) * (right - left)
      do t = 1_I4P, size(self%yaxis%ticks, kind=I4P)
         if (.not. within(self%yaxis, self%yaxis%ticks(t)%value)) cycle
         p = bottom - self%yaxis%to_unit(self%yaxis%ticks(t)%value) * (bottom - top)
         length = tick_length(self%yaxis%tics, self%yaxis%ticks(t)%major)
         if (self%yaxis%tics%out) then
            call backend%polyline([base, base - length], [p, p], FRAME_COLOR, 1.0_R8P, '')
            if (self%yaxis%tics%mirror .and. base == left) &
               call backend%polyline([right, right + length], [p, p], FRAME_COLOR, 1.0_R8P, '')
         else
            call backend%polyline([base, base + length], [p, p], FRAME_COLOR, 1.0_R8P, '')
            if (self%yaxis%tics%mirror .and. base == left) &
               call backend%polyline([right, right - length], [p, p], FRAME_COLOR, 1.0_R8P, '')
         endif
         if (.not. self%yaxis%ticks(t)%major) cycle
         if (self%yaxis%tics%rotate /= 0.0_R8P .and. backend%rotates_text()) then
            ! rotated (gnuplot `set ytics rotate [by A]`)
            call y_rotated_anchor(self%yaxis%tics, base - out_shift(self%yaxis%tics), p, .false., font_size, ax, ay, &
                                  text_anchor)
            call tick_label(backend, self%yaxis%tics, font_size, ax, ay, self%yaxis%ticks(t)%label, trim(text_anchor), &
                            self%yaxis%ticks(t)%sup, -self%yaxis%tics%rotate)
         else
            ! gnuplot: right-justified h_char left of the outward ticks, centred on the tick
            call tick_label(backend, self%yaxis%tics, font_size, base - merge(b%h, GAP, gnuplot_rules) - &
                            out_shift(self%yaxis%tics), p + 0.35_R8P * font_size, self%yaxis%ticks(t)%label, 'end', &
                            self%yaxis%ticks(t)%sup, 0.0_R8P)
         endif
      enddo
      call backend%end_group
      if (self%y2_active) then
         call backend%begin_group('fs-y2ticks')
         do t = 1_I4P, size(self%y2axis%ticks, kind=I4P)
            if (.not. within(self%y2axis, self%y2axis%ticks(t)%value)) cycle
            p = bottom - self%y2axis%to_unit(self%y2axis%ticks(t)%value) * (bottom - top)
            length = tick_length(self%y2axis%tics, self%y2axis%ticks(t)%major)
            if (self%y2axis%tics%out) then
               call backend%polyline([right, right + length], [p, p], FRAME_COLOR, 1.0_R8P, '')
               if (self%y2axis%tics%mirror) &
                  call backend%polyline([left, left - length], [p, p], FRAME_COLOR, 1.0_R8P, '')
            else
               call backend%polyline([right, right - length], [p, p], FRAME_COLOR, 1.0_R8P, '')
               if (self%y2axis%tics%mirror) call backend%polyline([left, left + length], [p, p], FRAME_COLOR, 1.0_R8P, &
                                                                  '')
            endif
            if (.not. self%y2axis%ticks(t)%major) cycle
            if (self%y2axis%tics%rotate /= 0.0_R8P .and. backend%rotates_text()) then
               call y_rotated_anchor(self%y2axis%tics, right + out_shift(self%y2axis%tics), p, .true., font_size, ax, &
                                     ay, text_anchor)
               call tick_label(backend, self%y2axis%tics, font_size, ax, ay, self%y2axis%ticks(t)%label, &
                               trim(text_anchor), self%y2axis%ticks(t)%sup, -self%y2axis%tics%rotate)
            else
               call tick_label(backend, self%y2axis%tics, font_size, right + merge(b%h, GAP, gnuplot_rules) + &
                               out_shift(self%y2axis%tics), p + 0.35_R8P * font_size, self%y2axis%ticks(t)%label, &
                               'start', self%y2axis%ticks(t)%sup, 0.0_R8P)
            endif
         enddo
         call backend%end_group
      endif
      if (self%x2_active) then
         ! above the top border, labels on a line ending a quarter font size above it (descenders)
         call backend%begin_group('fs-x2ticks')
         do t = 1_I4P, size(self%x2axis%ticks, kind=I4P)
            if (.not. within(self%x2axis, self%x2axis%ticks(t)%value)) cycle
            p = left + self%x2axis%to_unit(self%x2axis%ticks(t)%value) * (right - left)
            length = tick_length(self%x2axis%tics, self%x2axis%ticks(t)%major)
            if (self%x2axis%tics%out) then
               call backend%polyline([p, p], [top, top - length], FRAME_COLOR, 1.0_R8P, '')
               if (self%x2axis%tics%mirror) &
                  call backend%polyline([p, p], [bottom, bottom + length], FRAME_COLOR, 1.0_R8P, '')
            else
               call backend%polyline([p, p], [top, top + length], FRAME_COLOR, 1.0_R8P, '')
               if (self%x2axis%tics%mirror) &
                  call backend%polyline([p, p], [bottom, bottom - length], FRAME_COLOR, 1.0_R8P, '')
            endif
            if (.not. self%x2axis%ticks(t)%major) cycle
            if (self%x2_rise > 0.0_R8P) then
               ! rotated: centred on the tick, the lowest glyph GAP above the border (or the outward ticks)
               rise = rotated_rise(backend%text_width(self%x2axis%ticks(t)%label, self%x2axis%ticks(t)%sup, font_size), &
                                   self%x2axis%tics%rotate, self%x2axis%tics%anchor(), font_size)
               call tick_label(backend, self%x2axis%tics, font_size, &
                               p + 0.35_R8P * font_size * sin(self%x2axis%tics%rotate * PI_R8 / 180.0_R8P), &
                               top - out_shift(self%x2axis%tics) - GAP - rise(1), self%x2axis%ticks(t)%label, &
                               trim(self%x2axis%tics%anchor()), self%x2axis%ticks(t)%sup, -self%x2axis%tics%rotate)
            else
               if (gnuplot_rules) then
                  ! gnuplot: centred a v_char above the outward ticks (boundary.c x2tic_y)
                  call tick_label(backend, self%x2axis%tics, font_size, p, top - out_shift(self%x2axis%tics) - b%v + &
                                  0.35_R8P * element_px(backend, self%x2axis%tics%font, font_size), &
                                  self%x2axis%ticks(t)%label, 'middle', self%x2axis%ticks(t)%sup, 0.0_R8P)
               else
                  call tick_label(backend, self%x2axis%tics, font_size, p, &
                                  top - out_shift(self%x2axis%tics) - GAP - 0.25_R8P * font_size, &
                                  self%x2axis%ticks(t)%label, 'middle', self%x2axis%ticks(t)%sup, 0.0_R8P)
               endif
            endif
         enddo
         call backend%end_group
      endif
      if (gnuplot_rules) then
         ! gnuplot 6.0's places (boundary.c, draw_titles): each text's first line centred where gnuplot centres it, in
         ! the device's character cell, the baseline 0.35 of its font size lower; further lines a v_char of its font
         ! apart (down, or right for the rotated y labels)
         b = panel_boundary(self, backend, font_size)
         chv = [b%h, b%v]
         if (self%x2axis%has_label()) then
            ly = top - b%x2label_textheight
            if (b%x2label_textheight + b%x2label_yoffset >= 0.0_R8P) ly = ly - 1.5_R8P * b%x2tic_textheight - &
                                                                           b%x2tic_height
            lpx = element_px(backend, self%label_font(4), font_size)
            backend%literal = self%label_plain(4)
            call axis_text(0.5_R8P * (left + right), ly + 0.35_R8P * lpx, self%x2axis%label, 4_I4P, 0.0_R8P, &
                           [0.0_R8P, line_v(lpx)])
         endif
         if (self%xaxis%has_label()) then
            ly = bottom + b%xtic_height + b%xtic_textheight + 0.5_R8P * b%v
            if (.not. b%xticmode) ly = ly + 0.5_R8P * b%v
            lpx = element_px(backend, self%label_font(1), font_size)
            backend%literal = self%label_plain(1)
            call axis_text(0.5_R8P * (left + right), ly + 0.35_R8P * lpx, self%xaxis%label, 1_I4P, 0.0_R8P, &
                           [0.0_R8P, line_v(lpx)])
         endif
         if (self%yaxis%has_label()) then
            ! gnuplot's "much argued" quarter character to the right
            lx = left - b%ytic_width - b%ytic_textwidth - 0.5_R8P * b%ylabel_textwidth + 0.25_R8P * b%h
            lpx = element_px(backend, self%label_font(2), font_size)
            backend%literal = self%label_plain(2)
            call axis_text(lx + 0.35_R8P * lpx, 0.5_R8P * (top + bottom), self%yaxis%label, 2_I4P, -90.0_R8P, &
                           [line_v(lpx), 0.0_R8P])
         endif
         if (self%y2axis%has_label()) then
            lx = right + b%y2tic_width + b%y2tic_textwidth + 0.5_R8P * b%y2label_textwidth
            lpx = element_px(backend, self%label_font(3), font_size)
            backend%literal = self%label_plain(3)
            call axis_text(lx + 0.35_R8P * lpx, 0.5_R8P * (top + bottom), self%y2axis%label, 3_I4P, -90.0_R8P, &
                           [line_v(lpx), 0.0_R8P])
         endif
         backend%literal = .false.
         if (self%has_title()) then
            ! its lines and half a v_char above the plot, above the x2 tick labels, label and outward ticks unless an
            ! offset brings it down into the plot
            title_px = element_px(backend, self%title_font, font_size)
            title_y = top - (real(self%title_rows(), R8P) * b%title_v + 0.5_R8P * b%v)
            if (real(self%title_rows(), R8P) + self%title_offset(2) > 0.0_R8P) then
               title_y = title_y - b%x2tic_textheight - b%x2tic_height
               if (self%x2axis%has_label()) title_y = title_y - b%x2label_textheight
            endif
            backend%literal = self%title_plain
            backend%boxed = self%title_boxed
            backend%font = self%title_font
            block
               real(R8P) :: shift_px(2) !< Title shift [px, y down].

               shift_px = offset_px(self%title_offset, self%title_offset_system, [right - left, bottom - top], &
                                    self%canvas, font_size, chv)
               call text_rows(backend, 0.5_R8P * (left + right) + shift_px(1), title_y + 0.35_R8P * title_px + &
                              shift_px(2), self%title, trim(self%title_anchor), b%title_v, trim(self%title_color))
            endblock
            backend%literal = .false.
            backend%boxed = .false.
            backend%font = font_object()
         endif
      else
      if (self%x2axis%has_label()) then
         label_y = top - self%x2_room(font_size) + (LINE_HEIGHT - 0.25_R8P) * font_size
         ! on a text device, the row right above the x2 tick labels, as gnuplot's dumb terminal (the pixel gap could
         ! leave an empty row between them, depending on what lies above)
         if (backend%row_height() > 0.0_R8P .and. self%x2_active) then
            if (any(self%x2axis%ticks%major)) label_y = top - out_shift(self%x2axis%tics) - GAP - &
                                                       0.25_R8P * font_size - backend%row_height()
         endif
         backend%literal = self%label_plain(4)
         call axis_text(0.5_R8P * (left + right), label_y, self%x2axis%label, 4_I4P, 0.0_R8P)
         backend%literal = .false.
      endif
      backend%literal = self%label_plain(1)
      if (self%xaxis%has_label()) then
         if (angle /= 0.0_R8P .or. self%xaxis%tics%out) then
            ! below the rotated or moved tick labels
            depth = shift + GAP + LINE_HEIGHT * font_size * real(label_rows(self%xaxis%ticks) + self%group_rows(), R8P)
            if (angle /= 0.0_R8P) then
               extent = self%xlabels_extent(backend, font_size)
               depth = shift + extent(1) + LINE_HEIGHT * font_size * real(self%group_rows(), R8P)
            endif
            call axis_text(0.5_R8P * (left + right), bottom + depth + GAP + font_size, self%xaxis%label, 1_I4P, &
                           0.0_R8P)
         else
            call axis_text(0.5_R8P * (left + right), bottom + 2.0_R8P * GAP + (1.0_R8P + LINE_HEIGHT * &
                           real(label_rows(self%xaxis%ticks) + self%group_rows(), R8P)) * font_size, &
                           self%xaxis%label, 1_I4P, 0.0_R8P)
         endif
      endif
      backend%literal = self%label_plain(2)
      if (self%yaxis%has_label()) call axis_text(x0 + PAD + font_size, 0.5_R8P * (top + bottom), &
                                                 self%yaxis%label, 2_I4P, -90.0_R8P)
      backend%literal = self%label_plain(3)
      ! read upward as the y label, the glyphs on the left of the baseline
      if (self%y2axis%has_label()) call axis_text(x1 - PAD - 0.25_R8P * font_size, 0.5_R8P * (top + bottom), &
                                                  self%y2axis%label, 3_I4P, -90.0_R8P)
      backend%literal = .false.
      if (self%has_title()) then
         title_px = element_px(backend, self%title_font, font_size)
         title_step = row_step(backend, title_px)
         if (backend%row_height() > 0.0_R8P) then
            title_y = y0 + PAD + title_px
         else
            ! gnuplot 6.0 (boundary.c): the first line's middle a character height and a half below the panel's top
            ! (its lines a character height of its font apart); brought down into the plot by an offset, its lines
            ! and half a character height above the plot; the baseline 0.35 font sizes below the middle
            title_step = CHAR_HEIGHT * title_px
            if (real(self%title_rows(), R8P) + self%title_offset(2) > 0.0_R8P) then
               title_y = y0 + 1.5_R8P * CHAR_HEIGHT * font_size
               if (self%stamp .and. self%stamp_top .and. .not. self%stamp_rotate) title_y = title_y + &
                                                                                           LINE_HEIGHT * font_size
            else
               title_y = top - real(self%title_rows(), R8P) * title_step - 0.5_R8P * CHAR_HEIGHT * font_size
            endif
            title_y = title_y + 0.35_R8P * title_px
         endif
         ! on a text device, the row right above the x2 label or tick labels, with no empty row between them
         if (backend%row_height() > 0.0_R8P .and. self%x2_active) then
            if (self%x2axis%has_label() .and. any(self%x2axis%ticks%major)) then
               title_y = label_y - real(self%title_rows(), R8P) * backend%row_height()
            elseif (any(self%x2axis%ticks%major)) then
               title_y = top - out_shift(self%x2axis%tics) - GAP - 0.25_R8P * font_size - &
                         real(self%title_rows(), R8P) * backend%row_height()
            endif
         endif
         ! gnuplot `set title offset X,Y`: characters, y up
         ! `set title left|right`: the anchor at the same centre, as gnuplot
         backend%literal = self%title_plain
         backend%boxed = self%title_boxed
         backend%font = self%title_font
         ! a title on several lines (new lines in it, gnuplot's "\n"), each a row lower
         block
            real(R8P) :: shift_px(2) !< Title shift [px, y down].

            shift_px = offset_px(self%title_offset, self%title_offset_system, [right - left, bottom - top], &
                                 self%canvas, font_size)
            call text_rows(backend, 0.5_R8P * (left + right) + shift_px(1), title_y + shift_px(2), self%title, &
                           trim(self%title_anchor), title_step, trim(self%title_color))
         endblock
         backend%literal = .false.
         backend%boxed = .false.
         backend%font = font_object()
      endif
      endif
   endassociate
   contains
      subroutine axis_text(x, y, string, k, angle, step)
      !< Axis label `k` (1 x, 2 y, 3 y2, 4 x2) at (`x`, `y`) [px], rotated by `angle` (0 for none), shifted by its
      !< `set xlabel offset X,Y` [characters, y up] and in its `tc` color; with `step`, a line per new line in it, each
      !< `step` [px] from the one before.
      real(R8P),        intent(in)           :: x       !< Abscissa [px].
      real(R8P),        intent(in)           :: y       !< Ordinate [px].
      character(len=*), intent(in)           :: string  !< Label.
      integer(I4P),     intent(in)           :: k       !< Label: 1 x, 2 y, 3 y2, 4 x2.
      real(R8P),        intent(in)           :: angle   !< Rotation [degrees], 0 for none.
      real(R8P),        intent(in), optional :: step(2) !< From a line to the next [px].
      real(R8P)                              :: px      !< Shifted abscissa [px].
      real(R8P)                              :: py      !< Shifted ordinate [px].
      integer(I4P)                           :: a, e    !< A line's first and last characters.
      integer(I4P)                           :: line    !< Line counter.

      px = x + self%label_offset(1, k) * chv(1)
      py = y - self%label_offset(2, k) * chv(2)
      if (present(step) .and. index(string, new_line('a')) > 0) then
         a = 1_I4P
         line = 0_I4P
         do
            e = index(string(a:), new_line('a'), kind=I4P)
            if (e == 0_I4P) then
               e = len(string, kind=I4P)
            else
               e = a + e - 2_I4P
            endif
            if (e >= a) call axis_line(px + real(line, R8P) * step(1), py + real(line, R8P) * step(2), string(a:e), &
                                       k, angle)
            line = line + 1_I4P
            a = e + 2_I4P
            if (a > len(string, kind=I4P)) exit
         enddo
      else
         call axis_line(px, py, string, k, angle)
      endif
      endsubroutine axis_text

      subroutine axis_line(px, py, string, k, angle)
      !< A line of the axis label `k` at (`px`, `py`) [px], rotated by `angle`, in its font, box and color.
      real(R8P),        intent(in) :: px     !< Abscissa [px].
      real(R8P),        intent(in) :: py     !< Ordinate [px].
      character(len=*), intent(in) :: string !< Text.
      integer(I4P),     intent(in) :: k      !< Label: 1 x, 2 y, 3 y2, 4 x2.
      real(R8P),        intent(in) :: angle  !< Rotation [degrees], 0 for none.

      backend%boxed = btest(self%label_boxed, k - 1_I4P)
      backend%font = self%label_font(k)
      if (len_trim(self%label_color(k)) > 0) then
         if (angle /= 0.0_R8P) then
            call backend%text(px, py, string, 'middle', rotate=angle, color=trim(self%label_color(k)))
         else
            call backend%text(px, py, string, 'middle', color=trim(self%label_color(k)))
         endif
      elseif (angle /= 0.0_R8P) then
         call backend%text(px, py, string, 'middle', rotate=angle)
      else
         call backend%text(px, py, string, 'middle')
      endif
      backend%boxed = .false.
      backend%font = font_object()
      endsubroutine axis_line

      function xtic_baseline() result(y)
      !< Baseline of the first line of the x tick labels, gnuplot's (boundary.c xtic_y): centred a v_char below the
      !< outward ticks, on the x axis a tick length and a v_char below it.
      real(R8P) :: y   !< Baseline [px].
      real(R8P) :: tpx !< Font size of the labels [px].

      tpx = element_px(backend, self%xaxis%tics%font, font_size)
      if (base == area(4)) then
         y = area(4) + shift + b%v + 0.35_R8P * tpx
      else
         y = base + tick_length(self%xaxis%tics, .true.) + b%v + 0.35_R8P * tpx
      endif
      endfunction xtic_baseline

      function xtic_step() result(step)
      !< From a line of the x tick labels to the next: a v_char of their font.
      real(R8P) :: step !< Step [px].

      step = line_v(element_px(backend, self%xaxis%tics%font, font_size))
      endfunction xtic_step

      function line_v(size) result(v)
      !< v_char of the device at a font of `size` [px]: a label's line step.
      real(R8P), intent(in) :: size !< Font size [px].
      real(R8P)             :: v    !< v_char [px].
      real(R8P)             :: c(5) !< Cell.

      c = backend%char_cell(size)
      v = c(1)
      endfunction line_v

      pure function horizontal_span(axis) result(ends)
      !< Abscissae of the data range of `axis` on the plot area, clipped to it [px].
      type(axis_object), intent(in) :: axis    !< Axis.
      real(R8P)                     :: ends(2) !< Left and right [px].

      ends = area(1) + axis%to_unit([axis%data_lo, axis%data_hi]) * (area(2) - area(1))
      ends = [max(area(1), min(ends(1), ends(2))), min(area(2), max(ends(1), ends(2)))]
      endfunction horizontal_span

      pure function vertical_span(axis) result(ends)
      !< Ordinates of the data range of `axis` on the plot area, clipped to it [px], bottom first.
      type(axis_object), intent(in) :: axis    !< Axis.
      real(R8P)                     :: ends(2) !< Bottom and top [px].

      ends = area(4) - axis%to_unit([axis%data_lo, axis%data_hi]) * (area(4) - area(3))
      ends = [min(area(4), max(ends(1), ends(2))), max(area(3), min(ends(1), ends(2)))]
      endfunction vertical_span
   endsubroutine draw_frame


   subroutine draw_grid(self, backend, area)
   !< Draw grid lines at the ticks of `grid_lines` (the x and y major ones by default), in the grid style.
   class(axes_state),    intent(in)    :: self    !< Panel.
   class(backend_object), intent(inout) :: backend !< Output device.
   real(R8P),             intent(in)    :: area(4) !< Plot area: left, right, top, bottom [px].
   real(R8P)                            :: p       !< Tick position [px].
   integer(I4P)                         :: t       !< Tick counter.
   logical                              :: on(6)   !< x, y, x2, y2, mx, my lines.
   character(len=:), allocatable        :: color   !< Line color.
   character(len=:), allocatable        :: dashes  !< Dash array.

   ! a polar grid replaces the rectangular one, as gnuplot
   if (self%polar .and. self%grid_polar > 0.0_R8P) return
   on = self%grid_lines
   if (.not. any(on)) on(1:2) = .true.
   color = GRID_COLOR
   if (allocated(self%grid_lc)) color = self%grid_lc
   dashes = self%grid_dash_array()
   associate(left => area(1), right => area(2), top => area(3), bottom => area(4))
      do t = 1_I4P, size(self%xaxis%ticks, kind=I4P)
         if (.not. merge(on(1), on(5), self%xaxis%ticks(t)%major)) cycle
         p = left + self%xaxis%to_unit(self%xaxis%ticks(t)%value) * (right - left)
         call backend%polyline([p, p], [bottom, top], color, self%grid_lw, dashes)
      enddo
      do t = 1_I4P, size(self%yaxis%ticks, kind=I4P)
         if (.not. merge(on(2), on(6), self%yaxis%ticks(t)%major)) cycle
         p = bottom - self%yaxis%to_unit(self%yaxis%ticks(t)%value) * (bottom - top)
         call backend%polyline([left, right], [p, p], color, self%grid_lw, dashes)
      enddo
      if (on(3) .and. self%x2_active) then
         do t = 1_I4P, size(self%x2axis%ticks, kind=I4P)
            if (.not. self%x2axis%ticks(t)%major) cycle
            p = left + self%x2axis%to_unit(self%x2axis%ticks(t)%value) * (right - left)
            call backend%polyline([p, p], [bottom, top], color, self%grid_lw, dashes)
         enddo
      endif
      if (on(4) .and. self%y2_active) then
         do t = 1_I4P, size(self%y2axis%ticks, kind=I4P)
            if (.not. self%y2axis%ticks(t)%major) cycle
            p = bottom - self%y2axis%to_unit(self%y2axis%ticks(t)%value) * (bottom - top)
            call backend%polyline([left, right], [p, p], color, self%grid_lw, dashes)
         enddo
      endif
   endassociate
   endsubroutine draw_grid


   subroutine draw_zero_axes(self, backend)
   !< The zero axes in the plot area's unit square: y = 0 (xzeroaxis), x = 0 (yzeroaxis), y2 = 0, x2 = 0, where in range.
   class(axes_state),    intent(in)    :: self    !< Panel.
   class(backend_object), intent(inout) :: backend !< Output device.
   type(style_object)                   :: zline   !< Zero axes line.
   character(len=:), allocatable        :: color   !< Line color.
   real(R8P)                            :: u       !< Unit coordinate of the zero.

   color = FRAME_COLOR
   if (allocated(self%zero_lc)) color = self%zero_lc
   zline%dashtype = self%zero_dt
   zline%linewidth = self%zero_lw
   if (self%zero_axes(1) .and. .not. self%yaxis%log) then
      u = self%yaxis%to_unit(0.0_R8P)
      if (u >= 0.0_R8P .and. u <= 1.0_R8P) call backend%data_polyline([0.0_R8P, 1.0_R8P], [u, u], color, self%zero_lw, &
                                                                       zline%dasharray(self%dashes))
   endif
   if (self%zero_axes(2) .and. .not. self%xaxis%log) then
      u = self%xaxis%to_unit(0.0_R8P)
      if (u >= 0.0_R8P .and. u <= 1.0_R8P) call backend%data_polyline([u, u], [0.0_R8P, 1.0_R8P], color, self%zero_lw, &
                                                                       zline%dasharray(self%dashes))
   endif
   if (self%zero_axes(3) .and. self%y2_active .and. .not. self%y2axis%log) then
      u = self%y2axis%to_unit(0.0_R8P)
      if (u >= 0.0_R8P .and. u <= 1.0_R8P) call backend%data_polyline([0.0_R8P, 1.0_R8P], [u, u], color, self%zero_lw, &
                                                                       zline%dasharray(self%dashes))
   endif
   if (self%zero_axes(4) .and. self%x2_active .and. .not. self%x2axis%log) then
      u = self%x2axis%to_unit(0.0_R8P)
      if (u >= 0.0_R8P .and. u <= 1.0_R8P) call backend%data_polyline([u, u], [0.0_R8P, 1.0_R8P], color, self%zero_lw, &
                                                                       zline%dasharray(self%dashes))
   endif
   endsubroutine draw_zero_axes


   subroutine draw_key(self, backend, area, box, font_size, grid, extent, origin, sample3d)
   !< Draw the key at its place (`key_place`), or with its top left corner at `origin` (a 3D view's, gnuplot's
   !< do_3dkey_layout): right-aligned titles, style samples on their right; entries in a column, or row after row
   !< (`key_horizontal`). `sample3d` (a 3D or map view's): gnuplot's graph3d entries (do_3dkey_layout) about the anchor
   !< xl of each, from the first's (`sample3d(3)` [px]) a column width (`sample3d(4)`) apart: the sample from xl
   !< `sample3d(2)` long (before it with `reverse`), the text a key character (`sample3d(1)`) before (after) it, or
   !< `sample3d(5)` from xl left-justified (`Left`); without a first anchor (`sample3d(3)` -huge) the anchor from the
   !< text as foresight places it. The samples about the row centre 0.325 of the font size above the text's baseline,
   !< the fill samples half an entry (1.5 font sizes) high.
   class(axes_state),    intent(in)    :: self      !< Panel.
   class(backend_object), intent(inout) :: backend   !< Output device.
   real(R8P),             intent(in)    :: area(4)   !< Plot area: left, right, top, bottom [px].
   real(R8P),             intent(in)    :: box(4)    !< Panel box: left, top, right, bottom [px].
   real(R8P),             intent(in)    :: font_size !< Font size [px].
   integer(I4P),          intent(in)    :: grid(3)   !< Entries, columns, rows (`key_layout`).
   real(R8P),             intent(in)    :: extent(2) !< Key width and height [px] (`key_layout`).
   real(R8P),             intent(in), optional :: origin(2) !< Key top left corner [px], instead of its place.
   real(R8P),             intent(in), optional :: sample3d(5) !< 3D entries: key character, sample length, first
                                                                   !< anchor, column width, text extent [px].
   real(R8P)                            :: xs(2)     !< Sample abscissae [px].
   real(R8P)                            :: yc        !< Row centre ordinate [px].
   real(R8P)                            :: entry     !< Entry width, spacing included [px].
   real(R8P)                            :: left      !< Key left [px].
   real(R8P)                            :: top       !< Key top [px].
   integer(I4P)                         :: k         !< Entry counter.
   integer(I4P)                         :: s         !< Series counter.
   real(R8P)                            :: tx        !< Title abscissa [px].
   character(len=5)                     :: anchor    !< Title anchor.
   logical                              :: gk        !< gnuplot's 2D key (key_gnuplot).
   real(R8P)                            :: c(5)      !< Character cell [px] (gnuplot's key).
   real(R8P)                            :: krow      !< Key entry height [px] (gnuplot's key).
   real(R8P)                            :: ksample   !< Sample length [px] (gnuplot's key).
   real(R8P)                            :: kchar(2)  !< A character's width and height [px] (offsets).
   real(R8P)                            :: tpx       !< Key title font size [px].
   real(R8P)                            :: ct(5)     !< The title font's character cell [px].

   ! the key's texts in its font (`set key font`), its rows and widths by its size (key_layout)
   backend%font = self%key_font
   gk = key_gnuplot(self, backend) .and. .not. (present(origin) .or. present(sample3d))
   kchar = [CHAR_WIDTH * font_size, CHAR_HEIGHT * font_size]
   if (gk) then
      c = backend%char_cell(font_size)
      krow = key_entry_gnuplot(self, c)
      ksample = key_sample_gnuplot(self, c)
      kchar = c(2:1:-1)
   endif
   associate(width => extent(1), height => extent(2))
      entry = (width + GAP) / real(grid(2), R8P)
      if (gk) entry = width / real(grid(2), R8P)
      if (present(origin)) then
         left = origin(1)
         top = origin(2)
      elseif (self%key_at) then
         ! gnuplot `set key at`: the key box aligned on the position as a text, by left/right/center, top/bottom/center
         call key_anchor(left, top)
      else
      select case (self%key_place())
      case ('left', 'right')
         ! beside the plot, aligned with its border; gnuplot's a h_char from the page's side
         if (self%key_place() == 'left') then
            left = box(1) + merge(c(2), PAD, gk)
         else
            left = box(3) - merge(c(2), PAD, gk) - width
         endif
         select case (trim(self%key_v))
         case ('bottom')
            top = area(4) - height
         case ('center')
            top = 0.5_R8P * (area(3) + area(4) - height)
         case default
            top = area(3)
         endselect
      case ('top', 'bottom')
         ! above or below the plot, aligned with it
         select case (trim(self%key_h))
         case ('left')
            left = area(1)
         case ('right')
            left = area(2) - width
         case default
            left = 0.5_R8P * (area(1) + area(2) - width)
         endselect
         ! gnuplot's a v_tic from the page's top or bottom
         if (gk) then
            top = merge(box(2) + c(3), box(4) - c(3) - height, self%key_place() == 'top')
         elseif (self%key_place() == 'top') then
            top = area(3) - self%x2_room(font_size) - GAP - height
         else
            top = box(4) - PAD - height
         endif
      case default
         select case (trim(self%key_h))
         case ('left')
            left = area(1) + merge(c(2), PAD, gk)
         case ('center')
            left = 0.5_R8P * (area(1) + area(2) - width)
         case default
            left = area(2) - merge(c(2), PAD, gk) - width
         endselect
         ! gnuplot: a v_tic in from the border, a h_char from the side
         select case (trim(self%key_v))
         case ('bottom')
            top = area(4) - merge(c(3), GAP, gk) - height
         case ('center')
            top = 0.5_R8P * (area(3) + area(4) - height)
         case default
            top = area(3) + merge(c(3), GAP, gk)
         endselect
      endselect
      endif
      ! gnuplot `offset`: characters (or screen, graph fractions), y up
      select case (self%key_offset_unit(1))
      case (1_I4P)
         left = left + self%key_offset(1) * self%canvas(1)
      case (2_I4P)
         left = left + self%key_offset(1) * (area(2) - area(1))
      case default
         left = left + self%key_offset(1) * kchar(1)
      endselect
      select case (self%key_offset_unit(2))
      case (1_I4P)
         top = top - self%key_offset(2) * self%canvas(2)
      case (2_I4P)
         top = top - self%key_offset(2) * (area(4) - area(3))
      case default
         top = top - self%key_offset(2) * kchar(2)
      endselect
      if (self%key_opaque) then
         if (gk) then
            call backend%rect(left, top, width, height, 'none', WINDOW_FILL, 1.0_R8P)
         else
            call backend%rect(left - GAP, top - 0.5_R8P * GAP, width + 2.0_R8P * GAP, height + GAP, 'none', WINDOW_FILL, &
                              1.0_R8P)
         endif
      endif
      if (self%key_box) then
         ! gnuplot `set key box lc lw dt`
         block
            type(style_object)            :: bline  !< Box line.
            character(len=:), allocatable :: bcolor !< Box color.

            bcolor = FRAME_COLOR
            if (len_trim(self%key_box_lc) > 0) bcolor = trim(self%key_box_lc)
            if (gk) then
               ! gnuplot's: the key's bounds
               bline%dashtype = self%key_box_dt
               bline%linewidth = self%key_box_lw
               call backend%polyline([left, left + width, left + width, left, left], &
                                     [top, top, top + height, top + height, top], bcolor, self%key_box_lw, &
                                     bline%dasharray(self%dashes))
            elseif (self%key_box_dt == 1_I4P) then
               call backend%rect(left - GAP, top - 0.5_R8P * GAP, width + 2.0_R8P * GAP, height + GAP, bcolor, 'none', &
                                 self%key_box_lw)
            else
               bline%dashtype = self%key_box_dt
               bline%linewidth = self%key_box_lw
               call backend%polyline([left - GAP, left + width + GAP, left + width + GAP, left - GAP, left - GAP], &
                                     [top - 0.5_R8P * GAP, top - 0.5_R8P * GAP, top + height + 0.5_R8P * GAP, &
                                      top + height + 0.5_R8P * GAP, top - 0.5_R8P * GAP], bcolor, self%key_box_lw, &
                                     bline%dasharray(self%dashes))
            endif
         endblock
      endif
      if (allocated(self%key_title)) then
         if (len(self%key_title) > 0) then
            backend%literal = self%key_plain
            ! the title in its own font (`set key title "..." font`), else the key's
            tpx = element_px(backend, self%key_title_font, font_size)
            if (self%key_title_font%is_set()) backend%font = self%key_title_font
            if (gk) then
               ! gnuplot's: a line of the title font's v_char, its middle half of it under the key's top; a h_char in
               ! from a side, or centred
               ct = backend%char_cell(tpx)
               select case (trim(self%key_title_anchor))
               case ('start')
                  call backend%text(left + c(2), top + 0.5_R8P * ct(1) + 0.35_R8P * tpx, self%key_title, 'start')
               case ('end')
                  call backend%text(left + width - c(2), top + 0.5_R8P * ct(1) + 0.35_R8P * tpx, self%key_title, &
                                    'end')
               case default
                  call backend%text(left + 0.5_R8P * width, top + 0.5_R8P * ct(1) + 0.35_R8P * tpx, &
                                    self%key_title, 'middle')
               endselect
               backend%literal = .false.
               backend%font = self%key_font
               top = top + ct(1)
               ! a boxed key: a line under its title
               if (self%key_box) then
                  block
                     character(len=:), allocatable :: bcolor !< Box color.

                     bcolor = FRAME_COLOR
                     if (len_trim(self%key_box_lc) > 0) bcolor = trim(self%key_box_lc)
                     call backend%polyline([left, left + width], [top, top], bcolor, self%key_box_lw, '')
                  endblock
               endif
            else
            ! gnuplot `set key title "T" left|center|right`: at the left of the key, its middle or its right
            select case (trim(self%key_title_anchor))
            case ('start')
               call backend%text(left, top + 0.85_R8P * LINE_HEIGHT * tpx, self%key_title, 'start')
            case ('end')
               call backend%text(left + width, top + 0.85_R8P * LINE_HEIGHT * tpx, self%key_title, 'end')
            case default
               call backend%text(left + 0.5_R8P * width, top + 0.85_R8P * LINE_HEIGHT * tpx, self%key_title, &
                                 'middle')
            endselect
            backend%literal = .false.
            backend%font = self%key_font
            top = top + LINE_HEIGHT * tpx
            ! a boxed key: a line under its title, as gnuplot (the scripts')
            if (self%key_box .and. self%gnuplot_key) then
               block
                  character(len=:), allocatable :: bcolor !< Box color.

                  bcolor = FRAME_COLOR
                  if (len_trim(self%key_box_lc) > 0) bcolor = trim(self%key_box_lc)
                  call backend%polyline([left - GAP, left + width + GAP], [top + 0.1_R8P * font_size, &
                                        top + 0.1_R8P * font_size], bcolor, self%key_box_lw, '')
               endblock
            endif
            endif
         endif
      endif
   endassociate
   k = 0_I4P
   do s = 1_I4P, size(self%series, kind=I4P)
      if (len(self%series(s)%title) == 0 .or. self%is_readout(s) .or. self%stacked_column(s)) cycle
      if (self%series(s)%title_at > 0_I4P) cycle
      ! entry k (from 0) in its cell; with invert the rows mirrored, each entry in its column (gnuplot)
      call entry_place(k, xs, yc, tx, anchor)
      k = k + 1_I4P
      call backend%begin_group('fs-key-entry', series=s)
      if (present(sample3d)) then
         call entry3d(k - 1_I4P, sample3d, xs, tx, anchor)
         call key_sample_marks(self%series(s), backend, xs, yc + 0.025_R8P * font_size, font_size, &
                               half=0.375_R8P * font_size, dashes=self%dashes)
      else
         call key_sample_marks(self%series(s), backend, xs, yc, font_size, dashes=self%dashes)
      endif
      backend%literal = self%key_plain .or. self%series(s)%title_plain
      ! gnuplot `textcolor`: the titles in a color, or each in its series' (`variable`)
      if (trim(self%key_tc) == 'variable') then
         call backend%text(tx, yc + 0.35_R8P * font_size, self%series(s)%title, trim(anchor), &
                           color=self%series(s)%style%color)
      elseif (len_trim(self%key_tc) > 0) then
         call backend%text(tx, yc + 0.35_R8P * font_size, self%series(s)%title, trim(anchor), color=trim(self%key_tc))
      else
         call backend%text(tx, yc + 0.35_R8P * font_size, self%series(s)%title, trim(anchor))
      endif
      backend%literal = .false.
      call backend%end_group
   enddo
   ! the rows of column stacks, by their names, the last row first (as gnuplot): no series of their own
   s = self%stack_names()
   if (s > 0_I4P) then
      block
         type(style_object) :: row !< Style of a row.
         integer(I4P)       :: r   !< Row counter.

         do r = size(self%series(s)%texts, kind=I4P), 1_I4P, -1_I4P
            call entry_place(k, xs, yc, tx, anchor)
            k = k + 1_I4P
            row = self%series(s)%style
            row%color = default_color(r, self%linecolors)
            call backend%begin_group('fs-key-row')
            call backend%polygon([xs(1), xs(2), xs(2), xs(1)], &
                                 [yc + 0.35_R8P * font_size, yc + 0.35_R8P * font_size, yc - 0.35_R8P * font_size, &
                                  yc - 0.35_R8P * font_size], row%fill_color(), row%density, row%stroke_color(), &
                                 row%linewidth)
            backend%literal = self%key_plain
            call backend%text(tx, yc + 0.35_R8P * font_size, trim(self%series(s)%texts(r)), trim(anchor))
            backend%literal = .false.
            call backend%end_group
         enddo
      endblock
   endif
   backend%font = font_object()
   contains
      subroutine entry3d(n, s3, xs, tx, anchor)
      !< gnuplot's graph3d entry `n` (from 0), its sample and text about its anchor xl (do_3dkey_layout: key_sample_left
      !< and right, key_text_left and right); `tx`, `anchor` foresight's on entry. `s3` passed: nvfortran 26.9 misreads a
      !< host's optional dummy in an internal procedure.
      integer(I4P),     intent(in)    :: n      !< Entry.
      real(R8P),        intent(in)    :: s3(5)  !< 3D entries (draw_key's `sample3d`).
      real(R8P),        intent(out)   :: xs(2)  !< Sample abscissae [px].
      real(R8P),        intent(inout) :: tx     !< Title abscissa [px].
      character(len=5), intent(inout) :: anchor !< Title anchor.
      real(R8P)                       :: xl     !< The entry's anchor [px].
      integer(I4P)                    :: col    !< Its column.

      associate(h => s3(1), w => s3(2))
         if (s3(3) > -huge(1.0_R8P)) then
            col = merge(modulo(n, grid(2)), n / max(grid(3), 1_I4P), self%key_horizontal)
            xl = s3(3) + real(col, R8P) * s3(4)
         elseif (self%key_reverse) then
            ! from foresight's text: right of the sample
            xl = merge(tx - h, tx - s3(5), anchor == 'start')
         else
            xl = merge(tx + h, tx + s3(5), anchor == 'end  ')
         endif
         if (self%key_reverse) then
            xs = [xl - w, xl]
            tx = merge(xl + h, xl + s3(5), self%key_left)
         else
            xs = [xl, xl + w]
            tx = merge(xl - s3(5), xl - h, self%key_left)
         endif
         anchor = merge('start', 'end  ', self%key_left)
      endassociate
      endsubroutine entry3d

      subroutine entry_place(n, xs, yc, tx, anchor)
      !< Sample abscissae, row centre and title position of entry `n` (from 0): the sample at the right of its cell, or at
      !< its left (`reverse`); the title beside it, right-justified, or left-justified (`Left`), as gnuplot.
      integer(I4P),     intent(in)  :: n      !< Entry.
      real(R8P),        intent(out) :: xs(2)  !< Sample abscissae [px].
      real(R8P),        intent(out) :: yc     !< Row centre [px].
      real(R8P),        intent(out) :: tx     !< Title abscissa [px].
      character(len=5), intent(out) :: anchor !< Title anchor.
      real(R8P)                     :: cell(2) !< Cell left and right [px].
      integer(I4P)                  :: row     !< Row of the entry.
      integer(I4P)                  :: rows    !< Rows of the key.

      ! row after row (horizontal), column after column (vertical: more than one with `maxrows`); `invert` mirrors the
      ! rows (gnuplot flips the entries' heights in the key box: an entry keeps its column)
      if (self%key_horizontal) then
         cell(1) = left + real(modulo(n, grid(2)), R8P) * entry
         row = n / grid(2)
         rows = (grid(1) + grid(2) - 1_I4P) / grid(2)
      else
         cell(1) = left + real(n / grid(3), R8P) * entry
         row = modulo(n, grid(3))
         rows = grid(3)
      endif
      if (self%key_invert) row = rows - 1_I4P - row
      if (gk) then
         ! gnuplot's (do_key_sample): the sample from the entry's anchor xl, the title right-justified a h_char before
         ! it (`Left`: from the column's left), or with `reverse` the sample before xl and the title a h_char after it
         ! (right-justified at its column's end)
         yc = top + (real(row, R8P) + 0.5_R8P) * krow
         associate(h => c(2), widest => entry - ksample - 3.0_R8P * c(2) - self%key_extra * c(2))
            if (self%key_reverse) then
               xs = [cell(1) + h, cell(1) + h + ksample]
               tx = merge(xs(2) + h, xs(2) + h + widest + self%key_extra * h, self%key_left)
            else
               xs = [cell(1) + 2.0_R8P * h + widest + self%key_extra * h, &
                     cell(1) + 2.0_R8P * h + widest + self%key_extra * h + ksample]
               tx = merge(cell(1) + h, xs(1) - h, self%key_left)
            endif
         endassociate
         anchor = merge('start', 'end  ', self%key_left)
         return
      endif
      yc = top + (real(row, R8P) + 0.5_R8P) * self%key_spacing * LINE_HEIGHT * font_size
      cell(2) = cell(1) + entry - GAP
      if (self%key_reverse) then
         xs = [cell(1), cell(1) + self%key_sample(font_size)]
         tx = merge(xs(2) + GAP, cell(2), self%key_left)
      else
         xs = [cell(2) - self%key_sample(font_size), cell(2)]
         tx = merge(cell(1), xs(1) - GAP, self%key_left)
      endif
      anchor = merge('start', 'end  ', self%key_left)
      endsubroutine entry_place

      subroutine key_anchor(left, top)
      !< Left and top [px] of the key placed at `key_xy`: its box edge (`left`, `right`) or centre on the abscissa, its
      !< top, bottom or centre on the ordinate; `first` and `second` are the values of the x/y and x2/y2 axes, `graph`
      !< fractions of the plot area and `screen` of the page, from the bottom left.
      real(R8P), intent(out) :: left !< Key left [px].
      real(R8P), intent(out) :: top  !< Key top [px].
      real(R8P)              :: ax   !< Anchor abscissa [px].
      real(R8P)              :: ay   !< Anchor ordinate [px].

      select case (trim(self%key_system(1)))
      case ('graph')
         ax = area(1) + self%key_xy(1) * (area(2) - area(1))
      case ('screen')
         ax = self%key_xy(1) * self%canvas(1)
      case default
         if (trim(self%key_system(1)) == 'second' .and. self%x2_active) then
            ax = area(1) + self%x2axis%to_unit(self%key_xy(1)) * (area(2) - area(1))
         else
            ax = area(1) + self%xaxis%to_unit(self%key_xy(1)) * (area(2) - area(1))
         endif
      endselect
      select case (trim(self%key_system(2)))
      case ('graph')
         ay = area(4) - self%key_xy(2) * (area(4) - area(3))
      case ('screen')
         ay = (1.0_R8P - self%key_xy(2)) * self%canvas(2)
      case default
         if (trim(self%key_system(2)) == 'second' .and. self%y2_active) then
            ay = area(4) - self%y2axis%to_unit(self%key_xy(2)) * (area(4) - area(3))
         else
            ay = area(4) - self%yaxis%to_unit(self%key_xy(2)) * (area(4) - area(3))
         endif
      endselect
      if (gk) then
         ! gnuplot's (do_key_bounds): the key's bounds at the position, by its justification
         select case (trim(self%key_h))
         case ('left')
            left = ax
         case ('center')
            left = ax - 0.5_R8P * extent(1)
         case default
            left = ax - extent(1)
         endselect
         select case (trim(self%key_v))
         case ('bottom')
            top = ay - extent(2)
         case ('center')
            top = ay - 0.5_R8P * extent(2)
         case default
            top = ay
         endselect
         return
      endif
      select case (trim(self%key_h))
      case ('left')
         left = ax + GAP
      case ('center')
         left = ax - 0.5_R8P * extent(1)
      case default
         left = ax - extent(1) - GAP
      endselect
      select case (trim(self%key_v))
      case ('bottom')
         top = ay - extent(2) - 0.5_R8P * GAP
      case ('center')
         top = ay - 0.5_R8P * extent(2)
      case default
         top = ay + 0.5_R8P * GAP
      endselect
      endsubroutine key_anchor
   endsubroutine draw_key


   subroutine key_sample_marks(series, backend, xs, yc, font_size, half, dashes)
   !< The key sample of `series` from `xs(1)` to `xs(2)` about the row centre `yc` [px]: its fill (`half` high above
   !< and below the centre, 0.35 of the font size by default), line, error bars and point, as the series is drawn.
   type(series_object),   intent(in)           :: series    !< Series.
   class(backend_object), intent(inout)        :: backend   !< Output device.
   real(R8P),             intent(in)           :: xs(2)     !< Sample abscissae [px].
   real(R8P),             intent(in)           :: yc        !< Row centre [px].
   real(R8P),             intent(in)           :: font_size !< Font size [px].
   real(R8P),             intent(in), optional :: half      !< Half height of a fill sample [px].
   type(dash_table),      intent(in)           :: dashes    !< The figure's custom dash patterns.
   character(len=:), allocatable               :: sample    !< Color of the point sample.
   type(style_object)                          :: edged     !< Style of the fill sample.
   real(R8P)                                   :: h         !< Half height of a fill sample [px].

   if (series%key_blank) return
   h = 0.35_R8P * font_size
   if (present(half)) h = half
   if (series%style%fills()) then
      edged = series%style
      ! a script's filledcurves: its fill border around the sample, as gnuplot 6.0
      if (series%fill_edges > 0_I4P) edged%border = series%fill_border
      call backend%polygon([xs(1), xs(2), xs(2), xs(1)], [yc + h, yc + h, yc - h, yc - h], edged%fill_color(), &
                           edged%density, edged%stroke_color(), edged%linewidth)
      ! zerrorfill: its line across the fill, as gnuplot's key sample
      if (series%zerrorfill .and. allocated(series%style%color)) then
         if (trim(series%style%color) /= 'none') &
            call backend%polyline(xs, [yc, yc], series%style%color, series%style%linewidth, series%style%dasharray(dashes))
      endif
   endif
   if (allocated(series%key_text)) then
      ! `keyentry "text"`: the text from the sample's start, in the item's font and color (gnuplot 6.0)
      backend%font = series%font
      backend%boxed = series%text_boxed
      if (allocated(series%text_color)) then
         call backend%text(xs(1), yc + 0.35_R8P * font_size, series%key_text, 'start', color=series%text_color)
      else
         call backend%text(xs(1), yc + 0.35_R8P * font_size, series%key_text, 'start')
      endif
      backend%font = font_object()
      backend%boxed = .false.
      return
   endif
   if (series%style%with == WITH_LABELS .and. series%gnuplot_sample) then
      ! no sample, the point of `labels point` alone, as gnuplot 6.0
      if (.not. series%text_point) return
      sample = FRAME_COLOR
      if (allocated(series%text_color)) sample = series%text_color
      call backend%dots([0.5_R8P * (xs(1) + xs(2))], [yc], sample, series%style%point_diameter(), &
                        pt=series%style%pointtype)
      return
   endif
   if ((series%style%with == WITH_VECTORS .or. series%style%with == WITH_ARROWS) .and. series%gnuplot_sample) then
      ! the sample an arrow, its head at the right end, as gnuplot 6.0
      if (trim(series%style%color) == 'none') return
      call backend%polyline(xs, [yc, yc], series%style%color, series%style%linewidth, series%style%dasharray(dashes))
      call backend%polyline([xs(2) - 0.6_R8P * font_size, xs(2), xs(2) - 0.6_R8P * font_size], &
                            [yc + 0.16_R8P * font_size, yc, yc - 0.16_R8P * font_size], series%style%color, &
                            series%style%linewidth, '')
      return
   endif
   if ((series%style%draws_lines() .or. any(series%style%with == [WITH_IMPULSES, WITH_FINANCEBARS, WITH_VECTORS, &
                                                                  WITH_ARROWS])) .and. trim(series%style%color) /= 'none') &
      call backend%polyline(xs, [yc, yc], series%style%color, series%style%linewidth, series%style%dasharray(dashes))
   if (series%style%draws_ybars()) &
      call backend%polyline([0.5_R8P * (xs(1) + xs(2)), 0.5_R8P * (xs(1) + xs(2))], &
                            [yc - 0.4_R8P * font_size, yc + 0.4_R8P * font_size], series%style%color, &
                            series%style%linewidth, '')
   if (series%style%draws_xbars()) call backend%polyline(xs, [yc, yc], series%style%color, series%style%linewidth, '')
   if (series%style%draws_points()) then
      ! with a color per point, the point sample in the last point's color, as gnuplot (the line sample: the first's)
      sample = series%style%color
      if (allocated(series%colors)) then
         if (size(series%colors) > 0) sample = trim(series%colors(size(series%colors)))
      endif
      if (sample == 'none') return
      if (allocated(series%style%point_char)) then
         if (len(series%style%point_char) > 0) then
            ! gnuplot `pt "c"`: the character (in the `tc` color)
            if (allocated(series%text_color)) sample = series%text_color
            backend%literal = .true.
            call backend%text(0.5_R8P * (xs(1) + xs(2)), yc + 0.35_R8P * font_size, series%style%point_char, 'middle', &
                              color=sample)
            backend%literal = .false.
            return
         endif
      endif
      ! `pt variable`: a dot, as gnuplot's
      if (allocated(series%point_types)) then
         call backend%dots([0.5_R8P * (xs(1) + xs(2))], [yc], sample, series%style%point_diameter(), pt=0_I4P)
      else
         call backend%dots([0.5_R8P * (xs(1) + xs(2))], [yc], sample, series%style%point_diameter(), &
                           pt=series%style%pointtype)
      endif
   endif
   endsubroutine key_sample_marks


   subroutine draw_titles_at(self, backend, area, font_size)
   !< The titles placed by gnuplot's `title ... at`: `at beginning` right-justified before the first placeable point,
   !< `at end` left-justified after the last one (key or not), `at X,Y` a key entry (title right-justified at the
   !< screen position, its sample after it) while the key is shown; `left` or `right` after beginning or end justify it.
   !< Polar plots too (their series projected on the page).
   class(axes_state),    intent(in)    :: self      !< Panel.
   class(backend_object), intent(inout) :: backend   !< Output device.
   real(R8P),             intent(in)    :: area(4)   !< Plot area: left, right, top, bottom [px].
   real(R8P),             intent(in)    :: font_size !< Font size [px].
   logical, allocatable                 :: valid(:)  !< Placeable points.
   real(R8P)                            :: p(2)      !< Title anchor [px].
   real(R8P)                            :: xs(2)     !< Sample abscissae [px].
   integer(I4P)                         :: s         !< Series counter.
   integer(I4P)                         :: i         !< Point counter.
   character(len=5)                     :: anchor    !< Title anchor: start or end.

   if (.not. allocated(self%series)) return
   do s = 1_I4P, size(self%series, kind=I4P)
      if (self%series(s)%title_at == 0_I4P .or. len(self%series(s)%title) == 0) cycle
      if (self%series(s)%title_at == 3_I4P .or. self%series(s)%title_at == 4_I4P) then
         if (.not. self%key) cycle
         if (self%series(s)%title_at == 4_I4P) then
            ! graph coordinates: fractions of the plot area
            p = [area(1) + self%series(s)%title_xy(1) * (area(2) - area(1)), &
                 area(4) - self%series(s)%title_xy(2) * (area(4) - area(3))]
         else
            p = [self%series(s)%title_xy(1) * self%canvas(1), (1.0_R8P - self%series(s)%title_xy(2)) * self%canvas(2)]
         endif
         xs = [p(1) + GAP, p(1) + GAP + self%key_sample(font_size)]
         call backend%begin_group('fs-key-entry', series=s)
         call key_sample_marks(self%series(s), backend, xs, p(2), font_size, dashes=self%dashes)
         backend%literal = self%key_plain .or. self%series(s)%title_plain
         call backend%text(p(1), p(2) + 0.35_R8P * font_size, self%series(s)%title, 'end')
         backend%literal = .false.
         call backend%end_group
         cycle
      endif
      if (.not. allocated(self%series(s)%x)) cycle
      if (size(self%series(s)%x) == 0) cycle
      if (self%series(s)%x2 .and. self%series(s)%y2) then
         valid = self%series(s)%valid(self%x2axis, self%y2axis)
      elseif (self%series(s)%x2) then
         valid = self%series(s)%valid(self%x2axis, self%yaxis)
      elseif (self%series(s)%y2) then
         valid = self%series(s)%valid(self%xaxis, self%y2axis)
      else
         valid = self%series(s)%valid(self%xaxis, self%yaxis)
      endif
      if (.not. any(valid)) cycle
      ! the first or the last placeable point (a loop: nvfortran 26.9 refuses findloc on a logical array)
      if (self%series(s)%title_at == 1_I4P) then
         do i = 1_I4P, size(valid, kind=I4P)
            if (valid(i)) exit
         enddo
      else
         do i = size(valid, kind=I4P), 1_I4P, -1_I4P
            if (valid(i)) exit
         enddo
      endif
      if (self%series(s)%x2) then
         p(1) = self%x2axis%to_unit(self%series(s)%x(i))
      else
         p(1) = self%xaxis%to_unit(self%series(s)%x(i))
      endif
      if (self%series(s)%y2) then
         p(2) = self%y2axis%to_unit(self%series(s)%y(i))
      else
         p(2) = self%yaxis%to_unit(self%series(s)%y(i))
      endif
      p = [area(1) + p(1) * (area(2) - area(1)), area(4) - p(2) * (area(4) - area(3))]
      backend%literal = self%key_plain .or. self%series(s)%title_plain
      select case (self%series(s)%title_justify)
      case (1_I4P)
         anchor = 'start'
      case (2_I4P)
         anchor = 'end'
      case default
         anchor = trim(merge('end  ', 'start', self%series(s)%title_at == 1_I4P))
      endselect
      ! a title on several lines (gnuplot's "\n"), the first at the point, the next below
      if (index(self%series(s)%title, new_line('a')) > 0) then
         call text_rows(backend, p(1), p(2) + 0.35_R8P * font_size, self%series(s)%title, trim(anchor), &
                        row_step(backend, font_size), '')
      else
         call backend%text(p(1), p(2) + 0.35_R8P * font_size, self%series(s)%title, trim(anchor))
      endif
      backend%literal = .false.
   enddo
   endsubroutine draw_titles_at


   subroutine draw_readouts(self, backend, area, font_size, fill)
   !< Draw the block of readouts in `area`, as the key is placed inside the plot area: a column (or a row) of readouts,
   !< over an opaque window unless `fill`, where the readouts are alone in the panel and the digits grow until the
   !< block fills `area` (vector devices; text has one size), unless a digit size is set.
   class(axes_state),    intent(in)    :: self      !< Panel.
   class(backend_object), intent(inout) :: backend   !< Output device.
   real(R8P),             intent(in)    :: area(4)   !< Box: left, right, top, bottom [px].
   real(R8P),             intent(in)    :: font_size !< Font size [px].
   logical,               intent(in)    :: fill      !< Readouts alone, filling the box.
   type :: glass_object
      !< Readout content.
      integer(I4P), allocatable     :: masks(:) !< Segments of each cell.
      character(len=:), allocatable :: prefix   !< Text before the glass.
      character(len=:), allocatable :: suffix   !< Text after the glass.
   endtype glass_object
   type(glass_object), allocatable      :: glasses(:) !< Readouts, in series order.
   integer(I4P), allocatable            :: which(:)   !< Series of each readout.
   real(R8P),    allocatable            :: sizes(:,:) !< Width and height of each readout [px].
   real(R8P)                            :: height     !< Digit height [px].
   real(R8P)                            :: spacing    !< Space between readouts [px].
   real(R8P)                            :: block(2)   !< Block width and height [px].
   real(R8P)                            :: left       !< Block left [px].
   real(R8P)                            :: top        !< Block top [px].
   real(R8P)                            :: p          !< Position of the next readout [px].
   real(R8P)                            :: inset(2)   !< Block inset from the plot border, across and down [px].
   real(R8P)                            :: pad(2)     !< Window padding, across and down [px].
   integer(I4P)                         :: r          !< Readout counter.
   integer(I4P)                         :: s          !< Series counter.
   integer(I4P)                         :: along      !< Direction of the block: 1 a row, 2 a column.

   which = pack([(s, s = 1_I4P, size(self%series, kind=I4P))], [(self%is_readout(s), s = 1_I4P, &
                                                                  size(self%series, kind=I4P))])
   allocate(glasses(size(which)))
   do r = 1_I4P, size(which, kind=I4P)
      associate(series => self%series(which(r)))
         call readout_glass(series%format, last_finite(series%y), glasses(r)%masks, glasses(r)%prefix, &
                            glasses(r)%suffix)
      endassociate
   enddo
   along = merge(1_I4P, 2_I4P, self%readout_horizontal)
   spacing = merge(2.0_R8P, 1.0_R8P, self%readout_horizontal) * font_size
   height = DIGIT_HEIGHT * font_size
   if (self%readout_size > 0.0_R8P) then
      height = self%readout_size
   elseif (fill) then
      height = filling_height()
   endif
   call measure(height, sizes, block)
   select case (trim(self%readout_h))
   case ('right')
      left = area(2) - block(1)
   case ('center')
      left = 0.5_R8P * (area(1) + area(2) - block(1))
   case default
      left = area(1)
   endselect
   select case (trim(self%readout_v))
   case ('bottom')
      top = area(4) - block(2)
   case ('center')
      top = 0.5_R8P * (area(3) + area(4) - block(2))
   case default
      top = area(3)
   endselect
   if (.not. fill) then
      ! inside the plot area, the window clear of its border by a text cell at least: on a text device a smaller inset
      ! puts the window on the border row or column
      inset = [2.0_R8P * font_size, 2.0_R8P * LINE_HEIGHT * font_size]
      left = left + merge(-inset(1), merge(0.0_R8P, inset(1), trim(self%readout_h) == 'center'), &
                          trim(self%readout_h) == 'right')
      top = top + merge(-inset(2), merge(0.0_R8P, inset(2), trim(self%readout_v) == 'center'), &
                        trim(self%readout_v) == 'bottom')
   endif
   call backend%begin_group('fs-readouts')
   ! the window padding, a text cell, keeps the label off the window border on a text device too
   pad = [font_size, LINE_HEIGHT * font_size]
   if (.not. fill .and. self%readout_opaque) call backend%rect(left - pad(1), top - pad(2), block(1) + 2.0_R8P * pad(1), &
                                                               block(2) + 2.0_R8P * pad(2), FRAME_COLOR, WINDOW_FILL, &
                                                               1.0_R8P)
   p = merge(left, top, along == 1_I4P)
   do r = 1_I4P, size(which, kind=I4P)
      associate(series => self%series(which(r)))
         if (along == 1_I4P) then
            call backend%readout(p, top, height, glasses(r)%masks, series%title, glasses(r)%prefix, glasses(r)%suffix, &
                                 series%style%color, font_size)
         else
            call backend%readout(left, p, height, glasses(r)%masks, series%title, glasses(r)%prefix, glasses(r)%suffix, &
                                 series%style%color, font_size)
         endif
      endassociate
      p = p + sizes(along, r) + spacing
   enddo
   call backend%end_group
   contains
      subroutine measure(h, extents, total)
      !< Size of each readout and of the block at digit height `h`.
      real(R8P),              intent(in)  :: h          !< Digit height [px].
      real(R8P), allocatable, intent(out) :: extents(:,:) !< Width and height of each readout [px].
      real(R8P),              intent(out) :: total(2)   !< Block width and height [px].
      integer(I4P)                        :: k          !< Readout counter.

      allocate(extents(2, size(which)))
      do k = 1_I4P, size(which, kind=I4P)
         extents(:, k) = backend%readout_extent(h, size(glasses(k)%masks, kind=I4P), self%series(which(k))%title, &
                                                glasses(k)%prefix, glasses(k)%suffix, font_size)
      enddo
      total(along) = sum(extents(along, :)) + real(size(which) - 1, R8P) * spacing
      total(3_I4P - along) = maxval(extents(3_I4P - along, :))
      endsubroutine measure

      function filling_height() result(h)
      !< Largest digit height whose block fits `area`: readout sizes are affine in the digit height, measured at two
      !< heights; a device whose readouts do not grow (text) keeps the default.
      real(R8P)              :: h       !< Digit height [px].
      real(R8P), allocatable :: e1(:,:) !< Readout sizes at a unit height [px].
      real(R8P), allocatable :: e2(:,:) !< Readout sizes at twice the unit height [px].
      real(R8P)              :: t1(2)   !< Block size at a unit height [px].
      real(R8P)              :: t2(2)   !< Block size at twice the unit height [px].
      real(R8P)              :: room(2) !< Box width and height [px].
      integer(I4P)           :: d       !< Direction counter.

      call measure(font_size, e1, t1)
      call measure(2.0_R8P * font_size, e2, t2)
      room = [area(2) - area(1), area(4) - area(3)]
      h = huge(1.0_R8P)
      do d = 1_I4P, 2_I4P
         ! the block size along the stack is the sum of affine sizes (affine); across it, the largest one: bound each
         if (d == along) then
            call bound(t1(d), t2(d), room(d), h)
         else
            do s = 1_I4P, size(which, kind=I4P)
               call bound(e1(d, s), e2(d, s), room(d), h)
            enddo
         endif
      enddo
      if (h == huge(1.0_R8P)) h = DIGIT_HEIGHT * font_size
      h = max(h, font_size)
      endfunction filling_height

      pure subroutine bound(at1, at2, room, h)
      !< Lower `h` to the height whose size, `at1` at one font size and `at2` at two, reaches `room`.
      real(R8P), intent(in)    :: at1   !< Size at a digit height of one font size [px].
      real(R8P), intent(in)    :: at2   !< Size at a digit height of two font sizes [px].
      real(R8P), intent(in)    :: room  !< Room [px].
      real(R8P), intent(inout) :: h     !< Digit height [px].
      real(R8P)                :: slope !< Size per digit height.

      slope = (at2 - at1) / font_size
      if (slope > 0.0_R8P) h = min(h, font_size + (room - at1) / slope)
      endsubroutine bound
   endsubroutine draw_readouts


   pure subroutine key_layout(self, backend, font_size, room, grid, extent, tall)
   !< Key grid and size: entries (titled series), columns (1, or as many as `room` holds when horizontal) and rows;
   !< each entry is the widest title, a gap and the sample, with a gap between entries.
   class(axes_state),    intent(in)  :: self      !< Panel.
   class(backend_object), intent(in)  :: backend   !< Output device, for text widths.
   real(R8P),             intent(in)  :: font_size !< Font size [px].
   real(R8P),             intent(in)  :: room      !< Width available to a row of entries [px].
   real(R8P),             intent(in), optional :: tall !< Height available to a vertical key [px] (`gnuplot_key`).
   integer(I4P),          intent(out) :: grid(3)   !< Entries, columns, rows.
   real(R8P),             intent(out) :: extent(2) !< Key width and height [px].
   real(R8P)                          :: entry     !< Entry width, spacing included [px].
   integer(I4P)                       :: s         !< Series counter.
   integer(I4P)                       :: k         !< Row counter.
   real(R8P)                          :: c(5)      !< Character cell [px] (gnuplot's key).
   real(R8P)                          :: row       !< Key entry height [px] (gnuplot's key).
   real(R8P)                          :: tpx       !< Key title font size [px].
   real(R8P)                          :: ct(5)     !< The title font's character cell [px].

   grid = [0_I4P, 1_I4P, 0_I4P]
   entry = 0.0_R8P
   if (allocated(self%series)) then
      do s = 1_I4P, size(self%series, kind=I4P)
         if (len(self%series(s)%title) == 0 .or. self%is_readout(s) .or. self%stacked_column(s)) cycle
         if (self%series(s)%title_at > 0_I4P) cycle
         grid(1) = grid(1) + 1_I4P
         entry = max(entry, backend%text_width(self%series(s)%title, '', font_size))
      enddo
      ! the rows of column stacks, by their names
      s = self%stack_names()
      if (s > 0_I4P) then
         do k = 1_I4P, size(self%series(s)%texts, kind=I4P)
            grid(1) = grid(1) + 1_I4P
            entry = max(entry, backend%text_width(trim(self%series(s)%texts(k)), '', font_size))
         enddo
      endif
   endif
   if (key_gnuplot(self, backend)) then
      ! gnuplot's key (boundary.c do_key_layout) in the device's character cell: a column is the widest title, a
      ! character, the `width` characters, the sample and a character; rows a key entry high. The titles measured, a
      ! character more pads them (gnuplot's estimate of a title, its characters times h_char, mostly exceeds it)
      c = backend%char_cell(font_size)
      entry = entry + 2.0_R8P * c(2) + self%key_extra * c(2) + key_sample_gnuplot(self, c) + c(2)
      row = key_entry_gnuplot(self, c)
      if (self%key_columns > 0_I4P .and. grid(1) > 0_I4P) then
         grid(2) = min(grid(1), self%key_columns)
      elseif (self%key_horizontal .and. grid(1) > 0_I4P) then
         grid(2) = max(1_I4P, min(grid(1), int(room / entry, I4P)))
         if (self%key_maxcols > 0_I4P) grid(2) = min(grid(2), self%key_maxcols)
      elseif (self%key_maxrows > 0_I4P .and. grid(1) > self%key_maxrows) then
         grid(2) = (grid(1) + self%key_maxrows - 1_I4P) / self%key_maxrows
      elseif (self%gnuplot_key .and. present(tall) .and. grid(1) > 0_I4P) then
         k = max(1_I4P, int(tall / row, I4P))
         if (grid(1) > k) grid(2) = (grid(1) + k - 1_I4P) / k
      endif
      grid(3) = (grid(1) + grid(2) - 1_I4P) / grid(2)
      extent = [real(grid(2), R8P) * entry, real(grid(3), R8P) * row + self%key_height * row]
      ! a title: a line above the entries; a key narrower than it widens its columns (title, 2 characters, less the
      ! sample's characters)
      ! the title's row in its own font (gnuplot: its v_char in the title font)
      if (allocated(self%key_title)) then
         if (len(self%key_title) > 0) then
            tpx = element_px(backend, self%key_title_font, font_size)
            ct = backend%char_cell(tpx)
            extent(2) = extent(2) + ct(1)
            extent(1) = max(extent(1), backend%text_width(self%key_title, '', tpx) + &
                                       (2.0_R8P - key_samplen(self)) * c(2))
         endif
      endif
      return
   endif
   ! one font size of slack: vector devices only estimate text widths, and wide glyphs (m, w) exceed the estimate
   entry = entry + font_size + GAP + self%key_sample(font_size) + GAP + self%key_extra * CHAR_WIDTH * font_size
   if (self%key_columns > 0_I4P .and. grid(1) > 0_I4P) then
      ! gnuplot `columns N`: N columns, whatever fits
      grid(2) = min(grid(1), self%key_columns)
   elseif (self%key_horizontal .and. grid(1) > 0_I4P) then
      ! as many columns as fit, at most `maxcols`
      grid(2) = max(1_I4P, min(grid(1), int((room + GAP) / entry, I4P)))
      if (self%key_maxcols > 0_I4P) grid(2) = min(grid(2), self%key_maxcols)
   elseif (self%key_maxrows > 0_I4P .and. grid(1) > self%key_maxrows) then
      ! a vertical key of `maxrows` rows: as many columns as needed, filled top down
      grid(2) = (grid(1) + self%key_maxrows - 1_I4P) / self%key_maxrows
   elseif (self%gnuplot_key .and. present(tall) .and. grid(1) > 0_I4P) then
      ! gnuplot: a vertical key taller than the room wraps into columns, filled top down
      k = max(1_I4P, int(tall / (self%key_spacing * LINE_HEIGHT * font_size), I4P))
      if (grid(1) > k) grid(2) = (grid(1) + k - 1_I4P) / k
   endif
   grid(3) = (grid(1) + grid(2) - 1_I4P) / grid(2)
   extent = [real(grid(2), R8P) * entry - GAP, real(grid(3), R8P) * self%key_spacing * LINE_HEIGHT * font_size + &
             self%key_height * font_size]
   ! a title: a row above the entries in its font, the key at least as wide
   if (allocated(self%key_title)) then
      if (len(self%key_title) > 0) then
         tpx = element_px(backend, self%key_title_font, font_size)
         extent(1) = max(extent(1), backend%text_width(self%key_title, '', tpx) + font_size)
         extent(2) = extent(2) + LINE_HEIGHT * tpx
      endif
   endif
   endsubroutine key_layout


   pure function panel_boundary(self, backend, font_size) result(b)
   !< gnuplot 6.0's boundary of the panel on a vector device (boundary.c `boundary`): the device's character cell
   !< (`char_cell`, the terminal's v_char, h_char, v_tic, h_tic) and the room of the ticks, tick labels, axis labels and
   !< title around the plot area. gnuplot counts the characters of the widest tick label times h_char: here it is
   !< measured (#5 D7).
   class(axes_state),    intent(in) :: self      !< Panel.
   class(backend_object), intent(in) :: backend   !< Output device.
   real(R8P),             intent(in) :: font_size !< Font size [px].
   type(boundary_object)             :: b         !< Boundary.
   real(R8P)                         :: c(5)      !< A character cell.
   real(R8P)                         :: proj      !< Depth below their anchor of rotated x labels per unit width.
   integer(I4P)                      :: n         !< Lines.

   c = backend%char_cell(font_size)
   b%v = c(1)
   b%h = c(2)
   b%vtic = c(3)
   b%htic = c(4)
   ! the x ticks out of the border, their labels a line below them and a line of gap (rotated: their depth, the label
   ! left justified rising from below the tick unless right justified), a histogram group's titles a line more
   b%xticmode = ticks_set(self%xaxis)
   if (b%xticmode .and. self%xaxis%tics%out) b%xtic_height = b%vtic * self%xaxis%tics%scale(1)
   if (b%xticmode .and. .not. on_zero(self%xaxis%tics, self%yaxis)) then
      b%xtic_textheight = b%v * real(label_rows(self%xaxis%ticks) + 1_I4P, R8P)
      if (self%xaxis%tics%rotate /= 0.0_R8P .and. backend%rotates_text()) then
         proj = -sin(self%xaxis%tics%rotate * PI_R8 / 180.0_R8P)
         if (self%xaxis%tics%anchor() == 'end') proj = -proj
         if (proj > 0.0_R8P) b%xtic_textheight = widest_label(self%xaxis) * proj + b%v
      endif
      b%xtic_textheight = b%xtic_textheight + b%v * real(self%group_rows(), R8P)
   endif
   ! the x label: its lines (one more for enhanced text with sub- or superscripts) and 0.2 of one for the descenders,
   ! less its offset up; half a line more without x ticks
   if (self%xaxis%has_label()) then
      n = text_lines(self%xaxis%label)
      if (backend%enhanced .and. .not. self%label_plain(1) .and. scan(self%xaxis%label, '_^') > 0) n = n + 1_I4P
      b%xlabel_textheight = (real(n, R8P) + 0.2_R8P) * b%v - self%label_offset(2, 1) * b%v
      if (.not. b%xticmode) b%xlabel_textheight = b%xlabel_textheight + 0.5_R8P * b%v
   endif
   ! the x2 ticks, their labels (rotated: their rise) and the x2 label in its font
   if (self%x2_active .and. ticks_set(self%x2axis)) then
      if (self%x2axis%tics%out) b%x2tic_height = b%vtic * self%x2axis%tics%scale(1)
      b%x2tic_textheight = b%v * real(label_rows(self%x2axis%ticks), R8P) + self%x2_rise
   endif
   if (self%x2axis%has_label()) then
      c = backend%char_cell(element_px(backend, self%label_font(4), font_size))
      b%x2label_textheight = real(text_lines(self%x2axis%label), R8P) * c(1)
      b%x2label_yoffset = self%label_offset(2, 4) * b%v
   endif
   ! the title: a line of gap, its lines in its font unless an offset brings it down into the plot
   if (self%has_title()) then
      c = backend%char_cell(element_px(backend, self%title_font, font_size))
      b%title_v = c(1)
      b%title_textheight = b%v
      if (real(self%title_rows(), R8P) + self%title_offset(2) > 0.0_R8P) &
         b%title_textheight = b%title_textheight + real(self%title_rows(), R8P) * b%title_v
   endif
   ! the y ticks, their labels (two characters of gap; rotated: their lines and two more) or, without them, two
   ! characters before the y label; the y label, rotated: its lines
   if (ticks_set(self%yaxis) .and. self%yaxis%tics%out) b%ytic_width = b%htic * self%yaxis%tics%scale(1)
   if (ticks_set(self%yaxis) .and. .not. on_zero(self%yaxis%tics, self%xaxis)) then
      if (self%yaxis%tics%rotate /= 0.0_R8P .and. backend%rotates_text()) then
         b%ytic_textwidth = b%v * real(label_rows(self%yaxis%ticks) + 2_I4P, R8P)
      else
         b%ytic_textwidth = widest_label(self%yaxis) + 2.0_R8P * b%h
      endif
   elseif (self%yaxis%has_label()) then
      b%ytic_textwidth = 2.0_R8P * b%h
   endif
   if (self%yaxis%has_label()) b%ylabel_textwidth = merge(real(text_lines(self%yaxis%label), R8P) * b%v, &
                                                          3.0_R8P * b%h, backend%rotates_text())
   ! the y2 ticks, labels and label, as the y ones; half a line more for the label without y2 ticks
   b%y2ticmode = self%y2_active .and. ticks_set(self%y2axis)
   ! outward y2 ticks, or the outward mirror of the y ones (boundary.c: y2tic_width either way)
   if (self%y2axis%tics%out .and. .not. b%y2ticmode .and. ticks_set(self%yaxis) .and. self%yaxis%tics%mirror) &
      b%y2tic_width = b%htic * self%y2axis%tics%scale(1)
   if (b%y2ticmode) then
      if (self%y2axis%tics%out) b%y2tic_width = b%htic * self%y2axis%tics%scale(1)
      if (self%y2axis%tics%rotate /= 0.0_R8P .and. backend%rotates_text()) then
         b%y2tic_textwidth = b%v * real(label_rows(self%y2axis%ticks) + 2_I4P, R8P)
      else
         b%y2tic_textwidth = widest_label(self%y2axis) + 2.0_R8P * b%h
      endif
   endif
   if (self%y2axis%has_label()) then
      b%y2label_textwidth = merge(real(text_lines(self%y2axis%label), R8P) * b%v, 3.0_R8P * b%h, &
                                  backend%rotates_text())
      if (.not. b%y2ticmode .and. backend%rotates_text()) b%y2label_textwidth = b%y2label_textwidth + 0.5_R8P * b%v
   endif
   contains
      pure function ticks_set(axis) result(set)
      !< Whether the axis has ticks (gnuplot's ticmode).
      type(axis_object), intent(in) :: axis !< Axis.
      logical                       :: set  !< Ticks set.

      set = .false.
      if (axis%tics%mode == TICS_NONE .or. .not. allocated(axis%ticks)) return
      set = size(axis%ticks) > 0
      endfunction ticks_set

      pure function widest_label(axis) result(widest)
      !< Width of the widest major tick label of `axis` [px], measured by the device.
      type(axis_object), intent(in) :: axis   !< Axis.
      real(R8P)                     :: widest !< Width [px].
      integer(I4P)                  :: k      !< Tick counter.

      widest = 0.0_R8P
      do k = 1_I4P, size(axis%ticks, kind=I4P)
         if (axis%ticks(k)%major) widest = max(widest, backend%text_width(axis%ticks(k)%label, axis%ticks(k)%sup, &
                                                                          font_size))
      enddo
      endfunction widest_label
   endfunction panel_boundary


   pure function place_plot_area(self, backend, x0, y0, width, height, font_size, above) result(area)
   !< Plot area left by the margins that tick labels, axis labels, title and a key `above` need, measured by the device.
   class(axes_state),    intent(in) :: self       !< Panel.
   class(backend_object), intent(in) :: backend    !< Output device, for text widths.
   real(R8P),          intent(in) :: x0         !< Box left side [px].
   real(R8P),          intent(in) :: y0         !< Box top side [px].
   real(R8P),          intent(in) :: width      !< Box width [px].
   real(R8P),          intent(in) :: height     !< Box height [px].
   real(R8P),          intent(in) :: font_size  !< Font size [px].
   real(R8P),          intent(in) :: above      !< Room for a key between the title and the plot [px].
   real(R8P)                      :: area(4)    !< Plot area: left, right, top, bottom [px].
   real(R8P)                      :: margins(4) !< Left, right, top, bottom margins [px].
   type(boundary_object)          :: b          !< gnuplot's boundary (a vector device).
   real(R8P)                      :: chw, chh   !< A character's width and height [px] (`set lmargin` units).
   real(R8P)                      :: y2_margin  !< Right margin the second y axis needs [px].
   real(R8P)                      :: extent(3)  !< Rotated x labels: depth, left and right reach [px].
   logical                        :: rotated    !< The x tick labels are drawn rotated.
   logical                        :: autohist   !< Histograms on an autoscaled x axis.
   integer(I4P)                   :: t          !< Tick counter.

   rotated = self%xaxis%tics%rotate /= 0.0_R8P .and. backend%rotates_text()
   extent = 0.0_R8P
   if (rotated) extent = self%xlabels_extent(backend, font_size)
   ! y tick labels on the y axis (x = 0) take no margin
   if (on_zero(self%yaxis%tics, self%xaxis)) then
      margins(1) = PAD
   else
      if (self%yaxis%tics%rotate /= 0.0_R8P .and. backend%rotates_text()) then
         ! rotated (gnuplot `set ytics rotate`): the leftmost reach of the labels from the border
         margins(1) = PAD + rotated_room(self%yaxis, .false.)
      else
         margins(1) = PAD + labels_width(self%yaxis) + GAP
      endif
      if (self%yaxis%tics%out) margins(1) = margins(1) + tick_length(self%yaxis%tics, .true.)
   endif
   if (self%yaxis%has_label()) margins(1) = margins(1) + LINE_HEIGHT * font_size + GAP
   ! rotated x labels of the leftmost tick may reach beyond the left border
   if (rotated) margins(1) = max(margins(1), PAD + extent(2))
   ! the rightmost x tick label is centred on the border: half of it sticks out
   margins(2) = PAD
   if (rotated) then
      margins(2) = max(margins(2), PAD + extent(3))
   else
      do t = 1_I4P, size(self%xaxis%ticks, kind=I4P)
         if (self%xaxis%ticks(t)%major) margins(2) = max(margins(2), &
            0.5_R8P * backend%text_width(self%xaxis%ticks(t)%label, self%xaxis%ticks(t)%sup, font_size))
      enddo
   endif
   if (self%y2_active .or. self%y2axis%has_label()) then
      y2_margin = PAD
      if (self%y2_active) then
         if (any(self%y2axis%ticks%major)) then
            if (self%y2axis%tics%rotate /= 0.0_R8P .and. backend%rotates_text()) then
               y2_margin = y2_margin + rotated_room(self%y2axis, .true.)
            else
               y2_margin = y2_margin + labels_width(self%y2axis) + GAP
            endif
         endif
         if (self%y2axis%tics%out) y2_margin = y2_margin + tick_length(self%y2axis%tics, .true.)
      endif
      if (self%y2axis%has_label()) y2_margin = y2_margin + LINE_HEIGHT * font_size + GAP
      margins(2) = max(margins(2), y2_margin)
   endif
   if (self%colorbox .and. self%has_image(palette=.true.) .and. .not. (self%cbox%user .or. self%cbox%horizontal)) &
      margins(2) = margins(2) + self%colorbox_width(backend, font_size)
   margins(3) = PAD + 0.5_R8P * font_size
   if (self%has_title()) then
      if (backend%row_height() > 0.0_R8P) then
         ! a text device: the title's rows and a gap
         margins(3) = margins(3) + real(self%title_rows(), R8P) * LINE_HEIGHT * &
                      element_px(backend, self%title_font, font_size) + GAP
      else
         ! gnuplot 6.0 (boundary.c): a character height, the title's lines in its font (none when an offset brings
         ! the title down by them: inside the plot), a character height
         margins(3) = 2.0_R8P * CHAR_HEIGHT * font_size
         if (real(self%title_rows(), R8P) + self%title_offset(2) > 0.0_R8P) margins(3) = margins(3) + &
            real(self%title_rows(), R8P) * CHAR_HEIGHT * element_px(backend, self%title_font, font_size)
      endif
   endif
   ! the row of a timestamp at the top (gnuplot `set timestamp top`)
   if (self%stamp .and. self%stamp_top .and. .not. self%stamp_rotate) margins(3) = margins(3) + LINE_HEIGHT * font_size
   margins(3) = margins(3) + above + self%x2_room(font_size)
   ! the rightmost x2 tick label sticks out as the x one; rotated, by its reach right of the tick
   if (self%x2_active) then
      do t = 1_I4P, size(self%x2axis%ticks, kind=I4P)
         if (.not. self%x2axis%ticks(t)%major) cycle
         if (self%x2_rise > 0.0_R8P) then
            margins(2) = max(margins(2), rotated_reach(backend%text_width(self%x2axis%ticks(t)%label, &
                                                                          self%x2axis%ticks(t)%sup, font_size), &
                                                       self%x2axis%tics%rotate, self%x2axis%tics%anchor(), font_size))
         else
            margins(2) = max(margins(2), &
                             0.5_R8P * backend%text_width(self%x2axis%ticks(t)%label, self%x2axis%ticks(t)%sup, font_size))
         endif
      enddo
   endif
   ! the row of the x tick labels only if there are labels (gnuplot: 36 px with them, 16.8 without, at 400x300)
   margins(4) = PAD + 0.5_R8P * font_size
   ! x tick labels on the x axis (y = 0) take no margin
   if (on_zero(self%xaxis%tics, self%yaxis)) then
      continue
   elseif (any(self%xaxis%ticks%major)) then
      if (rotated) then
         margins(4) = PAD + out_shift(self%xaxis%tics) + extent(1)
      elseif (self%xaxis%tics%out) then
         margins(4) = PAD + GAP + LINE_HEIGHT * font_size * real(label_rows(self%xaxis%ticks), R8P) + &
                      tick_length(self%xaxis%tics, .true.)
      else
         margins(4) = PAD + GAP + LINE_HEIGHT * font_size * real(label_rows(self%xaxis%ticks), R8P)
      endif
      margins(4) = margins(4) + LINE_HEIGHT * font_size * real(self%group_rows(), R8P)
   elseif (self%xaxis%tics%out .and. size(self%xaxis%ticks) > 0) then
      margins(4) = margins(4) + tick_length(self%xaxis%tics, .true.)
   endif
   ! the x label's row, less its offset up (more for an offset down), as gnuplot's boundary
   if (self%xaxis%has_label()) margins(4) = margins(4) + max(0.0_R8P, LINE_HEIGHT * font_size + GAP - &
                                                              self%label_offset(2, 1) * CHAR_HEIGHT * font_size)
   if (self%polar .and. self%ttics%mode /= TICS_NONE) then
      ! theta labels outside the disc, as wide as "360"
      margins(1:2) = max(margins(1:2), PAD + GAP + backend%text_width('360', '', font_size))
      margins(3:4) = max(margins(3:4), [PAD, PAD] + GAP + LINE_HEIGHT * font_size + [above, 0.0_R8P])
   endif
   ! a horizontal color box at its default place: below the x labels
   if (self%colorbox .and. self%has_image(palette=.true.) .and. self%cbox%horizontal .and. .not. self%cbox%user) &
      margins(4) = margins(4) + self%colorbox_height(font_size)
   ! a timestamp: its row at the bottom, or its column reading upward on the left (gnuplot `set timestamp`)
   if (self%stamp) then
      if (self%stamp_rotate) then
         margins(1) = margins(1) + 1.75_R8P * font_size
      elseif (.not. self%stamp_top) then
         margins(4) = margins(4) + LINE_HEIGHT * font_size
      endif
   endif
   chw = CHAR_WIDTH * font_size
   chh = CHAR_HEIGHT * font_size
   if (.not. backend%row_height() > 0.0_R8P) then
      ! a vector device: gnuplot 6.0's auto margins (boundary.c), in its terminal's character cell
      b = panel_boundary(self, backend, font_size)
      chw = b%h
      chh = b%v
      ! left: the y label (or a rotated timestamp), the outward ticks and the tick labels, at least 2 h_char; half one more
      margins(1) = b%ylabel_textwidth
      if (self%stamp .and. self%stamp_rotate) margins(1) = max(margins(1), 2.5_R8P * b%h)
      margins(1) = max(margins(1) + b%ytic_width + b%ytic_textwidth, 2.0_R8P * b%h) + 0.5_R8P * b%h
      ! right: 2 h_char, the y2 ticks, tick labels and label, one more h_char; the color box; listed x tick labels
      ! sticking out of the right border
      margins(2) = 3.0_R8P * b%h + b%y2tic_width + b%y2tic_textwidth + b%y2label_textwidth
      ! the color box (boundary.c): the tentative plot (2 h_char from the right) narrowed by 0.1 of its width and 3
      ! h_char, then the y2 room and one h_char
      if (self%colorbox .and. self%has_image(palette=.true.) .and. .not. (self%cbox%user .or. self%cbox%horizontal)) &
         margins(2) = 6.0_R8P * b%h + 0.1_R8P * (width - 2.0_R8P * b%h - margins(1)) + b%y2tic_width + &
                      b%y2tic_textwidth + b%y2label_textwidth
      if (self%xaxis%tics%has_list() .and. .not. rotated) then
         do t = 1_I4P, size(self%xaxis%ticks, kind=I4P)
            if (.not. self%xaxis%ticks(t)%major) cycle
            if (self%xaxis%to_unit(self%xaxis%ticks(t)%value) < 1.0_R8P - 1.0e-9_R8P) cycle
            margins(2) = max(margins(2), b%h + 0.5_R8P * backend%text_width(self%xaxis%ticks(t)%label, &
                                                                             self%xaxis%ticks(t)%sup, font_size))
         enddo
      endif
      ! rotated x tick labels (gnuplot 6.0, probed: rotate by 30, 45, 60 and their negatives, the range's end at the
      ! last label or past it): each label's run along the x axis, its width times |cos(angle)|, ends a h_char inside
      ! the canvas; a label at the fraction f of the axis bounds the plot's right side at L + (W - h - run - L) / f (the
      ! width measured, #5 D7; gnuplot counts characters). Not for histograms on an autoscaled x axis: gnuplot lays the
      ! margins out before the histograms fix the range (histograms2.dem keeps the default right margin, the same plot
      ! with its range set does not)
      autohist = .false.
      if (allocated(self%series) .and. .not. self%xaxis%max_fixed) &
         autohist = any(self%series(:)%style%with == WITH_HISTOGRAMS)
      if (rotated .and. .not. autohist) then
         block
            real(R8P) :: f   !< Tick position along the axis, 0 to 1.
            real(R8P) :: run !< Label run along the x axis [px].

            do t = 1_I4P, size(self%xaxis%ticks, kind=I4P)
               if (.not. self%xaxis%ticks(t)%major) cycle
               if (len(self%xaxis%ticks(t)%label) == 0) cycle
               f = self%xaxis%to_unit(self%xaxis%ticks(t)%value)
               if (f <= 1.0e-9_R8P .or. f > 1.0_R8P + 1.0e-9_R8P) cycle
               run = backend%text_width(self%xaxis%ticks(t)%label, self%xaxis%ticks(t)%sup, font_size) * &
                     abs(cos(self%xaxis%tics%rotate * acos(-1.0_R8P) / 180.0_R8P))
               margins(2) = max(margins(2), width - (margins(1) + (width - b%h - run - margins(1)) / f))
            enddo
         endblock
      endif
      ! top and bottom: gnuplot's (gnuplot_tb_margins)
      margins(3:4) = gnuplot_tb_margins(self, b, font_size, height, above)
   endif
   area = [x0 + margins(1), x0 + width - margins(2), y0 + margins(3), y0 + height - margins(4)]
   ! margins set: characters from the panel box, or the border at a fraction of the page (gnuplot `at screen`, from the
   ! bottom left)
   if (self%margin_user(1) >= 0.0_R8P) area(1) = merge(self%margin_user(1) * self%canvas(1), &
                                                       x0 + self%margin_user(1) * chw, &
                                                       self%margin_screen(1))
   if (self%margin_user(2) >= 0.0_R8P) area(2) = merge(self%margin_user(2) * self%canvas(1), &
                                                       x0 + width - self%margin_user(2) * chw, &
                                                       self%margin_screen(2))
   if (self%margin_user(3) >= 0.0_R8P) area(3) = merge((1.0_R8P - self%margin_user(3)) * self%canvas(2), &
                                                       y0 + self%margin_user(3) * chh, self%margin_screen(3))
   if (self%margin_user(4) >= 0.0_R8P) area(4) = merge((1.0_R8P - self%margin_user(4)) * self%canvas(2), &
                                                       y0 + height - self%margin_user(4) * chh, &
                                                       self%margin_screen(4))
   if (self%ratio > 0.0_R8P) then
      call fit_ratio(area, self%ratio)
   elseif (self%ratio < 0.0_R8P) then
      ! gnuplot `set size ratio -R`: a y unit R times an x unit, from the ranges set up so far (refined twice)
      associate(dx => abs(self%xaxis%hi - self%xaxis%lo), dy => abs(self%yaxis%hi - self%yaxis%lo))
         if (dx > 0.0_R8P .and. dy > 0.0_R8P .and. .not. (self%xaxis%log .or. self%yaxis%log)) &
            call fit_ratio(area, -self%ratio * dy / dx)
      endassociate
   endif
   contains
      pure subroutine fit_ratio(area, ratio)
      !< Shrink the plot area to the height over width `ratio`, as gnuplot `set size ratio` (boundary.c, probed on
      !< gnuplot 6.0): the side whose margin is set `at screen` is kept (the left before the right, the bottom before
      !< the top), else the area is centred.
      !< The area is an argument: a pure procedure defines no host-associated variable (F2018 C1594).
      real(R8P), intent(inout) :: area(4) !< Plot area [px].
      real(R8P), intent(in)    :: ratio   !< Height over width.
      real(R8P)                :: w       !< Width [px].
      real(R8P)                :: h       !< Height [px].

      w = area(2) - area(1)
      h = area(4) - area(3)
      if (h > ratio * w) then
         if (self%margin_user(4) >= 0.0_R8P .and. self%margin_screen(4)) then
            area(3) = area(4) - ratio * w
         elseif (self%margin_user(3) >= 0.0_R8P .and. self%margin_screen(3)) then
            area(4) = area(3) + ratio * w
         else
            area(3) = area(3) + 0.5_R8P * (h - ratio * w)
            area(4) = area(3) + ratio * w
         endif
      else
         if (self%margin_user(1) >= 0.0_R8P .and. self%margin_screen(1)) then
            area(2) = area(1) + h / ratio
         elseif (self%margin_user(2) >= 0.0_R8P .and. self%margin_screen(2)) then
            area(1) = area(2) - h / ratio
         else
            area(1) = area(1) + 0.5_R8P * (w - h / ratio)
            area(2) = area(1) + h / ratio
         endif
      endif
      endsubroutine fit_ratio

      pure function labels_width(axis) result(widest)
      !< Width of the widest major tick label of a vertical `axis` [px], measured by the device.
      type(axis_object), intent(in) :: axis   !< Axis.
      real(R8P)                     :: widest !< Width [px].
      integer(I4P)                  :: k      !< Tick counter.

      widest = 0.0_R8P
      do k = 1_I4P, size(axis%ticks, kind=I4P)
         if (axis%ticks(k)%major) widest = max(widest, backend%text_width(axis%ticks(k)%label, axis%ticks(k)%sup, &
                                                                          font_size))
      enddo
      endfunction labels_width

      pure function rotated_room(axis, second) result(room)
      !< Room [px] out of the border of the rotated major tick labels of a vertical `axis` (`second`: the y2 one, at the
      !< right), placed as `y_rotated_anchor` places them, at least GAP.
      type(axis_object), intent(in) :: axis   !< Axis.
      logical,           intent(in) :: second !< The y2 axis.
      real(R8P)                     :: room   !< Room [px].
      real(R8P)                     :: ax, ay !< Baseline anchor, from a border at 0 [px].
      real(R8P)                     :: span(2) !< Leftmost and rightmost of a label from its anchor [px].
      character(len=6)              :: anchor !< Text anchor.
      integer(I4P)                  :: k      !< Tick counter.

      room = GAP
      call y_rotated_anchor(axis%tics, 0.0_R8P, 0.0_R8P, second, font_size, ax, ay, anchor)
      do k = 1_I4P, size(axis%ticks, kind=I4P)
         if (.not. axis%ticks(k)%major) cycle
         span = rotated_span(backend%text_width(axis%ticks(k)%label, axis%ticks(k)%sup, font_size), axis%tics%rotate, &
                             anchor, font_size)
         if (second) then
            room = max(room, ax + span(2))
         else
            room = max(room, -(ax + span(1)))
         endif
      enddo
      endfunction rotated_room
   endfunction place_plot_area


   subroutine draw_colorbox(self, backend, area, panel, font_size, geo, box3d)
   !< The color box: the palette gradient over the color axis, its frame (`border`), ticks, labels and label. Vertical,
   !< low values at the bottom (at the top with `invert`), at the right of the plot by default; horizontal, low values
   !< at the left, below the x labels by default; or in the `user` box (canvas fractions from the bottom left).
   !< A map view's (`geo`), as gnuplot's: from 1.025 to 1.075 of the plot width and a character width right, the plot
   !< height, its ticks on both sides inward, the labels a character width right.
   class(axes_state),    intent(in)    :: self      !< Panel.
   class(backend_object), intent(inout) :: backend   !< Output device.
   real(R8P),             intent(in)    :: area(4)   !< Plot area: left, right, top, bottom [px].
   real(R8P),             intent(in)    :: panel(:)  !< Panel box: left, top, right, bottom [px].
   real(R8P),             intent(in)    :: font_size !< Font size [px].
   type(map_geometry),    intent(in), optional :: geo !< Geometry of a map view (of a 3D view with `box3d`).
   real(R8P),             intent(in), optional :: box3d(:) !< A 3D view's default box: left, top, width, height [px].
   logical                              :: mapped    !< A map view's default box.
   character(len=:), allocatable        :: gcol      !< Grid line color.
   real(R8P)                            :: label_gap !< Tick labels right of the box [px].
   real(R8P)                            :: label_dy  !< Their baseline below the tick [px].
   integer(I4P), allocatable            :: rgba(:,:,:) !< Gradient.
   type(palette_object)                 :: p         !< Effective palette.
   real(R8P)                            :: box(4)    !< Box left, top, width, height [px].
   real(R8P)                            :: pos       !< Tick position [px].
   real(R8P)                            :: g         !< Gray level.
   real(R8P)                            :: widest    !< Widest tick label [px].
   logical                              :: labelled  !< Any tick label.
   real(R8P)                            :: cb_major  !< Major tick length [px].
   real(R8P)                            :: cb_minor  !< Minor tick length [px].
   real(R8P)                            :: cb_out    !< Outward tick length the labels clear [px].
   real(R8P)                            :: cell(5)   !< The device's character cell (v, h, v_tic, h_tic, drop).
   logical                              :: gnu       !< gnuplot's box geometry (a map, 3D or 2D default box).
   integer(I4P)                         :: n         !< Gradient steps.
   integer(I4P)                         :: k         !< Counter.

   if (self%cbox%user) then
      box(3:4) = self%cbox%size * self%canvas
      box(1) = self%cbox%origin(1) * self%canvas(1)
      box(2) = (1.0_R8P - self%cbox%origin(2)) * self%canvas(2) - box(4)
   elseif (self%cbox%horizontal) then
      box = [area(1), panel(4) - PAD - self%colorbox_height(font_size) + GAP, area(2) - area(1), &
             COLORBOX_SIZE * font_size]
   else
      box = [panel(3) - PAD - self%colorbox_width(backend, font_size) + GAP, area(3), COLORBOX_SIZE * font_size, &
             area(4) - area(3)]
   endif
   mapped = .false.
   if (present(geo)) mapped = .not. (self%cbox%user .or. self%cbox%horizontal)
   label_gap = GAP
   label_dy = 0.35_R8P * font_size
   ! a 2D panel's default box on a vector device (color.c): from 1.025 to 1.075 of the plot width, the plot height,
   ! moved right by outward mirrored cb or y ticks; ticks h_tic long on both sides, labels h_char right of the box
   cell = backend%char_cell(font_size)
   gnu = mapped
   if (.not. (mapped .or. self%cbox%user .or. self%cbox%horizontal .or. backend%row_height() > 0.0_R8P)) then
      gnu = .true.
      box = [area(1) + 1.025_R8P * (area(2) - area(1)), area(3), 0.05_R8P * (area(2) - area(1)), area(4) - area(3)]
      ! beyond the room of the y2 ticks, tick labels and label (boundary.c's color_box.xoffset), with an auto margin
      if (self%margin_user(2) < 0.0_R8P) then
         block
            type(boundary_object) :: b !< gnuplot's boundary.

            b = panel_boundary(self, backend, font_size)
            box(1) = box(1) + b%y2tic_width + b%y2tic_textwidth + b%y2label_textwidth
         endblock
      endif
      if (self%cbaxis%tics%out .and. self%cbaxis%tics%mirror) &
         box(1) = box(1) + cell(4) * self%cbaxis%tics%scale(1)
      if (self%yaxis%tics%out .and. self%yaxis%tics%mirror) box(1) = box(1) + cell(4) * self%yaxis%tics%scale(1)
      label_gap = cell(2)
      ! centred on the tick: the baseline 0.35 font sizes lower (the y tick labels' rule; cairolatex's centre)
      label_dy = 0.35_R8P * font_size
   endif
   if (mapped) then
      ! gnuplot's (color.c, probed on gnuplot 6.0): 0.025 of the map's width right of it, a character more when the y
      ! tics are drawn (mirrored or not), a tick more for outward y tics and one for outward cb tics
      box = [area(2) + 0.025_R8P * (area(2) - area(1)), area(3), 0.05_R8P * (area(2) - area(1)), &
             area(4) - area(3)]
      if (self%yaxis%tics%mode /= TICS_NONE) then
         box(1) = box(1) + geo%hchar
         if (self%yaxis%tics%out) box(1) = box(1) + geo%vtic
      endif
      if (self%cbaxis%tics%out) box(1) = box(1) + geo%vtic
      ! a 3D view's (gnuplot's draw_color_smooth_box: beside the plot, from the view's middle and scale)
      if (present(box3d)) box = box3d(1:4)
      label_gap = geo%hchar
      label_dy = geo%shift
   endif
   p = effective_palette(self%palette, backend%theme%name)
   n = 256_I4P
   if (p%maxcolors > 0_I4P) n = p%maxcolors
   if (self%cbox%horizontal) then
      allocate(rgba(4, n, 1))
   else
      allocate(rgba(4, 1, n))
   endif
   do k = 1_I4P, n
      ! left to right low to high; top to bottom high to low (low to high inverted)
      g = (real(k, R8P) - 0.5_R8P) / real(n, R8P)
      if (.not. (self%cbox%horizontal .or. self%cbox%invert)) g = 1.0_R8P - g
      if (self%cbox%horizontal) then
         rgba(1:3, k, 1) = p%rgb(g)
         rgba(4, k, 1) = 255_I4P
      else
         rgba(1:3, 1, k) = p%rgb(g)
         rgba(4, 1, k) = 255_I4P
      endif
   enddo
   widest = 0.0_R8P
   labelled = .false.
   cb_major = tick_length(self%cbaxis%tics, .true.)
   cb_minor = tick_length(self%cbaxis%tics, .false.)
   if (mapped) then
      cb_major = geo%vtic * self%cbaxis%tics%scale(1)
      cb_minor = geo%vtic * self%cbaxis%tics%scale(2)
   elseif (gnu) then
      cb_major = cell(4) * self%cbaxis%tics%scale(1)
      cb_minor = cell(4) * self%cbaxis%tics%scale(2)
   endif
   ! outward ticks: the labels beyond them (gnuplot's len > 0)
   cb_out = 0.0_R8P
   if (gnu .and. self%cbaxis%tics%out) then
      cb_out = cb_major
      cb_major = -cb_major
      cb_minor = -cb_minor
   endif
   call backend%begin_group('fs-colorbox')
   associate(left => box(1), top => box(2), bw => box(3), bh => box(4))
      call backend%image(left, top, left + bw, top + bh, rgba)
      if (self%cbox%border) call backend%rect(left, top, bw, bh, FRAME_COLOR, 'none', 1.0_R8P)
      ! `set grid cb mcb`: lines across the box at the ticks, in the grid style (gnuplot's cbtick_callback)
      if (any(self%grid_cb)) then
         gcol = GRID_COLOR
         if (allocated(self%grid_lc)) gcol = self%grid_lc
         do k = 1_I4P, size(self%cbaxis%ticks, kind=I4P)
            if (.not. self%grid_cb(merge(1_I4P, 2_I4P, self%cbaxis%ticks(k)%major))) cycle
            if (.not. self%cbaxis%ticks(k)%major .and. self%cbaxis%tics%minor == MINOR_DEFAULT) cycle
            if (self%cbox%horizontal) then
               pos = left + self%cbaxis%to_unit(self%cbaxis%ticks(k)%value) * bw
               call backend%polyline([pos, pos], [top, top + bh], gcol, self%grid_lw, self%grid_dash_array())
            else
               pos = self%cbaxis%to_unit(self%cbaxis%ticks(k)%value) * bh
               pos = merge(top + pos, top + bh - pos, self%cbox%invert)
               call backend%polyline([left, left + bw], [pos, pos], gcol, self%grid_lw, self%grid_dash_array())
            endif
         enddo
      endif
      do k = 1_I4P, size(self%cbaxis%ticks, kind=I4P)
         if (.not. self%cbaxis%ticks(k)%major) then
            ! minor ticks once set (mcbtics): the log decade multiples are not drawn by default
            if (self%cbaxis%tics%minor == MINOR_DEFAULT) cycle
            if (self%cbox%horizontal) then
               pos = left + self%cbaxis%to_unit(self%cbaxis%ticks(k)%value) * bw
               call backend%polyline([pos, pos], [top + bh, top + bh - cb_minor], FRAME_COLOR, 1.0_R8P, '')
            else
               pos = self%cbaxis%to_unit(self%cbaxis%ticks(k)%value) * bh
               pos = merge(top + pos, top + bh - pos, self%cbox%invert)
               call backend%polyline([left + bw, left + bw - cb_minor], [pos, pos], FRAME_COLOR, 1.0_R8P, '')
               if (gnu) call backend%polyline([left, left + cb_minor], [pos, pos], FRAME_COLOR, 1.0_R8P, '')
            endif
            cycle
         endif
         labelled = .true.
         if (self%cbox%horizontal) then
            pos = left + self%cbaxis%to_unit(self%cbaxis%ticks(k)%value) * bw
            call backend%polyline([pos, pos], [top + bh, top + bh - cb_major], FRAME_COLOR, 1.0_R8P, '')
            backend%font = self%cbaxis%tics%font
            call backend%text(pos, top + bh + GAP + font_size, self%cbaxis%ticks(k)%label, 'middle', &
                              sup=self%cbaxis%ticks(k)%sup)
            backend%font = font_object()
         else
            pos = self%cbaxis%to_unit(self%cbaxis%ticks(k)%value) * bh
            pos = merge(top + pos, top + bh - pos, self%cbox%invert)
            call backend%polyline([left + bw, left + bw - cb_major], [pos, pos], FRAME_COLOR, 1.0_R8P, '')
            if (gnu) call backend%polyline([left, left + cb_major], [pos, pos], FRAME_COLOR, 1.0_R8P, '')
            backend%font = self%cbaxis%tics%font
            call backend%text(left + bw + label_gap + cb_out, pos + label_dy, self%cbaxis%ticks(k)%label, 'start', &
                              sup=self%cbaxis%ticks(k)%sup)
            backend%font = font_object()
         endif
      enddo
      ! as colorbox_width: over every tick
      do k = 1_I4P, size(self%cbaxis%ticks, kind=I4P)
         widest = max(widest, backend%text_width(self%cbaxis%ticks(k)%label, self%cbaxis%ticks(k)%sup, font_size))
      enddo
      if (self%cbaxis%has_label()) then
         ! `set cblabel offset X,Y` in gnuplot's character units (svg: h_char 0.7, v_char 1.5 font sizes), `norotate`
         ! horizontal about the same centre, `tc` its color
         block
            real(R8P)                     :: lx    !< Label anchor abscissa [px].
            real(R8P)                     :: ly    !< Label anchor ordinate [px].
            character(len=:), allocatable :: color !< Label color.

            backend%font = self%cblabel_font
            backend%literal = self%label_plain(7)
            color = trim(self%label_color(7))
            if (self%cbox%horizontal) then
               lx = left + 0.5_R8P * bw
               ly = top + bh + GAP + font_size + merge(GAP + LINE_HEIGHT * font_size, 0.0_R8P, labelled)
            elseif (gnu .and. .not. backend%row_height() > 0.0_R8P) then
               ! color.c: centred (widest + 1.5) h_char right of the box (the widest tick label measured, #5 D7), beyond
               ! outward ticks; its baseline 0.35 font sizes below the centre along the text's up direction
               lx = left + bw + widest + 1.5_R8P * cell(2) + cb_out + 0.35_R8P * font_size
               ly = top + 0.5_R8P * bh
            else
               lx = left + bw + 3.0_R8P * GAP + widest + (LINE_HEIGHT - 0.25_R8P) * font_size
               ly = top + 0.5_R8P * bh
            endif
            if (gnu .and. .not. backend%row_height() > 0.0_R8P) then
               lx = lx + self%label_offset(1, 7) * cell(2)
               ly = ly - self%label_offset(2, 7) * cell(1)
            else
               lx = lx + self%label_offset(1, 7) * 0.7_R8P * font_size
               ly = ly - self%label_offset(2, 7) * 1.5_R8P * font_size
            endif
            if (self%cblabel_norotate .and. .not. self%cbox%horizontal) then
               ! about the centre of the vertical one (gnuplot's svg: 0.325 font sizes each way)
               lx = lx - 0.325_R8P * font_size
               ly = ly + 0.325_R8P * font_size
            endif
            if (self%cbox%horizontal .or. self%cblabel_norotate) then
               if (len(color) > 0) then
                  call backend%text(lx, ly, self%cbaxis%label, 'middle', color=color)
               else
                  call backend%text(lx, ly, self%cbaxis%label, 'middle')
               endif
            elseif (len(color) > 0) then
               call backend%text(lx, ly, self%cbaxis%label, 'middle', rotate=-90.0_R8P, color=color)
            else
               call backend%text(lx, ly, self%cbaxis%label, 'middle', rotate=-90.0_R8P)
            endif
            backend%font = font_object()
            backend%literal = .false.
         endblock
      endif
   endassociate
   call backend%end_group
   endsubroutine draw_colorbox


   subroutine setup_axes(self, area, raw, host)
   !< Effective ranges and ticks for the plot area: x from every series, each y axis from its own series and the points
   !< inside the x range, as gnuplot. The second y axis is active when it has data or both its ends are fixed; the second
   !< x axis also when its ticks are set, then on the range of the first one without data of its own (gnuplot).
   !<
   !< A polar panel sets up its r axis from the series as given (`raw`, theta:r), projects them into its series, and
   !< autoscales x and y to the disc of the largest radius, as gnuplot.
   class(axes_state),  intent(inout)        :: self    !< Panel.
   real(R8P),           intent(in)           :: area(4) !< Plot area: left, right, top, bottom [px].
   type(series_object), intent(in), optional :: raw(:)  !< Series of a polar panel, theta:r.
   class(expression_host), intent(inout), optional :: host !< Interpreter of the link maps.
   real(R8P)                         :: radius    !< Disc radius of a polar panel [r units from the pole].
   real(R8P)                         :: xmin(2)   !< Smallest abscissa, per x axis.
   real(R8P)                         :: xmax(2)   !< Largest abscissa, per x axis.
   real(R8P)                         :: ymin(2)   !< Smallest ordinate, per y axis.
   real(R8P)                         :: ymax(2)   !< Largest ordinate, per y axis.
   logical                           :: found(2)  !< Any placeable point, per y axis.
   logical                           :: xfound(2) !< Any placeable point, per x axis.
   integer(I4P)                      :: s         !< Series counter.

   if (self%polar) then
      call setup_polar
   else
      call self%axes_extent(xmin, xmax, ymin, ymax, found, xfound)
   endif
   ! a panel with an image fits its pixel edges, as gnuplot
   self%xaxis%tight = self%has_image() .or. self%xaxis%noextend
   self%yaxis%tight = self%has_image() .or. self%yaxis%noextend
   call collect_labels
   call self%xaxis%setup(xmin(1), xmax(1), xfound(1), area(2) - area(1))
   if (self%nonlinear_x .and. .not. self%polar .and. allocated(self%link_maps)) &
      call nonlinear_axis(self%xaxis, self%link_maps, 5_I4P, area(2) - area(1), xmin(1), xmax(1), xfound(1), host)
   self%x2_active = .not. self%polar .and. (xfound(2) .or. (self%x2axis%min_fixed .and. self%x2axis%max_fixed) .or. &
                                            self%x2axis%tics%mode /= TICS_NONE)
   if (self%x2_active .and. self%link_x2) then
      ! gnuplot `set link x2`: the range of x; with `via`, ticks at nice x2 values placed at their x
      if (self%link_x2_via .and. allocated(self%link_maps)) then
         call linked_axis(self%x2axis, self%xaxis, k=1_I4P, npx=area(2) - area(1), maps=self%link_maps, host=host)
      else
         call linked_axis(self%x2axis, self%xaxis, k=1_I4P, npx=area(2) - area(1))
      endif
   elseif (self%x2_active) then
      ! no data of its own: the range of the first x axis, as is (gnuplot)
      self%x2axis%tight = self%has_image() .or. .not. xfound(2) .or. self%x2axis%noextend
      if (xfound(2)) then
         call self%x2axis%setup(xmin(2), xmax(2), .true., area(2) - area(1))
      else
         call self%x2axis%setup(min(self%xaxis%lo, self%xaxis%hi), max(self%xaxis%lo, self%xaxis%hi), .true., &
                                area(2) - area(1))
      endif
   endif
   xmin = huge(1.0_R8P)
   xmax = -huge(1.0_R8P)
   xfound = .false.
   ymin = huge(1.0_R8P)
   ymax = -huge(1.0_R8P)
   found = .false.
   if (self%polar) then
      ymin(1) = -radius
      ymax(1) = radius
      found(1) = .true.
   endif
   do s = 1_I4P, size(self%series, kind=I4P)
      if (self%is_readout(s) .or. self%polar) cycle
      call self%series_extent(s, .true., xmin, xmax, ymin, ymax, found, xfound)
   enddo
   call self%yaxis%setup(ymin(1), ymax(1), found(1), area(4) - area(3))
   if (self%nonlinear_y .and. .not. self%polar .and. allocated(self%link_maps)) &
      call nonlinear_axis(self%yaxis, self%link_maps, 7_I4P, area(4) - area(3), ymin(1), ymax(1), found(1), host)
   self%y2_active = found(2) .or. (self%y2axis%min_fixed .and. self%y2axis%max_fixed)
   self%y2axis%tight = self%y2axis%noextend
   if (self%link_y2) then
      self%y2_active = self%y2axis%tics%mode /= TICS_NONE
      if (self%y2_active .and. self%link_y2_via .and. allocated(self%link_maps)) then
         call linked_axis(self%y2axis, self%yaxis, k=3_I4P, npx=area(4) - area(3), maps=self%link_maps, host=host)
      elseif (self%y2_active) then
         call linked_axis(self%y2axis, self%yaxis, k=3_I4P, npx=area(4) - area(3))
      endif
   elseif (self%y2_active) then
      call self%y2axis%setup(ymin(2), ymax(2), found(2), area(4) - area(3))
   endif
   ! tick labels on several lines (a time format `%m/%d\n%H:%M`) on the x axis only: one line elsewhere
   if (allocated(self%yaxis%ticks)) call one_line(self%yaxis%ticks)
   if (allocated(self%y2axis%ticks)) call one_line(self%y2axis%ticks)
   if (allocated(self%x2axis%ticks)) call one_line(self%x2axis%ticks)
   if (allocated(self%xaxis%ticks) .and. self%xaxis%tics%rotate /= 0.0_R8P) call one_line(self%xaxis%ticks)
   ! the color axis of the palette series, or of the labels in palette colors alone (gnuplot sets it up as well)
   if (self%has_image(palette=.true.) .or. notes_in_palette(self)) call setup_colors
   contains

      subroutine setup_polar
      !< The r axis from the largest |r| of the series (the pole at r = 0 unless set), extended to the r ticks; the
      !< series projected; x and y over the disc.
      real(R8P) :: rmax  !< Largest |r|.
      real(R8P) :: rmin  !< r at the pole.
      logical   :: any_r !< Any point.

      ! the points of theta outside a set trange are undefined, as gnuplot 6.0: out of the autoscale and of the drawing
      self%series = raw
      call polar_window(self%series, [self%taxis%min_fixed, self%taxis%max_fixed], &
                        [self%taxis%min_user, self%taxis%max_user])
      ! gnuplot `filledcurves [above|below] r=V`: the bands to the circle r = V, closed polygons of theta:r
      call polar_bands(self%series)
      call polar_extent(self%series, rmax, any_r)
      rmin = 0.0_R8P
      if (self%raxis%log) then
         ! gnuplot `set logscale r`: the pole at the r axis start, the radius log10(r / rmin); without a set start, the
         ! smallest positive r
         call polar_positive_min(self%series, rmin)
         if (.not. rmin > 0.0_R8P) rmin = 1.0_R8P
      endif
      if (self%raxis%min_fixed) rmin = self%raxis%min_user
      ! `set rrange [*:*] noextend`: the autoscaled r not extended to the ticks
      self%raxis%tight = self%raxis%noextend
      if (self%raxis%min_fixed .and. self%raxis%max_fixed .and. self%raxis%min_user > self%raxis%max_user .and. &
          .not. self%raxis%log) then
         ! a reversed r axis: the start at the pole, the end on the rim
         call self%raxis%setup(self%raxis%max_user, self%raxis%min_user, .true., &
                               0.5_R8P * min(area(2) - area(1), area(4) - area(3)))
      else
         if (.not. any_r .or. .not. rmax > rmin) rmax = merge(rmin * 10.0_R8P, rmin + 1.0_R8P, self%raxis%log)
         call self%raxis%setup(merge(rmin, 0.0_R8P, self%raxis%log), rmax, .true., &
                               0.5_R8P * min(area(2) - area(1), area(4) - area(3)))
      endif
      radius = polar_rho(self%raxis, self%raxis%hi)
      call polar_project(self%series, self%raxis%lo, self%raxis%min_fixed .or. self%raxis%log, self%degrees, &
                         self%theta_origin, self%theta_clockwise, self%raxis%log, self%raxis%hi < self%raxis%lo, radius)
      xmin(1) = -radius
      xmax(1) = radius
      found = [.true., .false.]
      xfound = [.true., .false.]
      endsubroutine setup_polar

      subroutine setup_colors
      !< The color axis over the finite values of the images (the positive ones on a log axis; or `cbrange`), a linear
      !< one extended to its ticks as gnuplot 6.0 (not a log one, nor with `noextend` or `set autoscale cbfix`, nor
      !< without a color box in a 2D plot: gnuplot's plot extends the range to the ticks it draws, its splot always).
      real(R8P) :: zmin  !< Smallest value.
      real(R8P) :: zmax  !< Largest value.
      logical   :: any_z !< Any finite value.

      real(R8P) :: npx   !< Color box length [px].

      call image_range(self%series, zmin, zmax, any_z, positive=self%cbaxis%log)
      if (self%cbox%user) then
         npx = merge(self%cbox%size(1) * self%canvas(1), self%cbox%size(2) * self%canvas(2), self%cbox%horizontal)
      else
         npx = merge(area(2) - area(1), area(4) - area(3), self%cbox%horizontal)
      endif
      self%cbaxis%tight = self%cbaxis%log .or. self%cbaxis%noextend .or. (.not. self%colorbox .and. .not. self%three_d) &
                          .or. .not. self%has_image(palette=.true.)
      call self%cbaxis%setup(zmin, zmax, any_z, npx)
      endsubroutine setup_colors

      subroutine collect_labels
      !< Text labels of every series on their axis (x, x2 at the abscissae; y, y2 at the ordinates), by value (the first
      !< label of a value wins), ascending; shown where the axis has ticks (x2, y2: once set, as gnuplot 6.0).
      call axis_labels('x ', self%xaxis)
      call axis_labels('x2', self%x2axis)
      call axis_labels('y ', self%yaxis)
      call axis_labels('y2', self%y2axis)
      endsubroutine collect_labels

      subroutine axis_labels(name, axis)
      !< The text labels of the series marking axis `name`, set on `axis` (left as they are if none).
      character(len=2),  intent(in)    :: name !< Axis name.
      type(axis_object), intent(inout) :: axis !< The axis.
      type(tick_object), allocatable :: labels(:) !< Labels.
      type(tick_object)              :: t         !< Swap buffer.
      real(R8P)                      :: value     !< Labelled value.
      integer(I4P)                   :: i         !< Point counter.
      integer(I4P)                   :: j         !< Sort counter.
      integer(I4P)                   :: n         !< Labels.

      allocate(labels(0))
      do s = 1_I4P, size(self%series, kind=I4P)
         ! a blank label is no tick, but with `blank_ticks` (a script's `xtic("")`, the rug, as gnuplot)
         if (allocated(self%series(s)%xlabels) .and. self%series(s)%label_axis == name) then
            associate(series => self%series(s))
               do i = 1_I4P, min(size(series%x, kind=I4P), size(series%xlabels, kind=I4P))
                  value = series%x(i)
                  if (name(1:1) == 'y') value = series%y(i)
                  if (.not. ieee_is_finite(value)) cycle
                  if (len_trim(series%xlabels(i)) == 0 .and. .not. series%blank_ticks) cycle
                  if (size(labels) > 0) then
                     if (any(labels%value == value)) cycle
                  endif
                  call push(labels, tick_object(value=value, major=.true., label=trim(series%xlabels(i)), sup=''))
               enddo
            endassociate
         endif
         if (allocated(self%series(s)%xlabels2) .and. self%series(s)%label_axis2 == name) then
            associate(series => self%series(s))
               do i = 1_I4P, min(size(series%x, kind=I4P), size(series%xlabels2, kind=I4P))
                  value = series%x(i)
                  if (name(1:1) == 'y') value = series%y(i)
                  if (.not. ieee_is_finite(value)) cycle
                  if (size(labels) > 0) then
                     if (any(labels%value == value)) cycle
                  endif
                  call push(labels, tick_object(value=value, major=.true., label=trim(series%xlabels2(i)), sup=''))
               enddo
            endassociate
         endif
      enddo
      n = size(labels, kind=I4P)
      do i = 2_I4P, n
         t = labels(i)
         j = i - 1_I4P
         do while (j >= 1_I4P)
            if (labels(j)%value <= t%value) exit
            labels(j + 1_I4P) = labels(j)
            j = j - 1_I4P
         enddo
         labels(j + 1_I4P) = t
      enddo
      call move_alloc(labels, axis%labels)
      endsubroutine axis_labels
   endsubroutine setup_axes


   subroutine linked_axis(second, first, maps, k, npx, host)
   !< The secondary axis `second` linked to `first` (gnuplot `set link`): the same range; with `maps` (`maps(k)`
   !< forward, `k + 1` inverse) its automatic ticks are those of the primary range, labelled by their mapped values (as
   !< gnuplot 6.0), its other ticks (a step, a list) made over the forward range in its own units and placed at their
   !< inverse, the labels its values. A module procedure: as an internal one of setup_axes, given a component of
   !< its host's panel, nvfortran 26.9 stopped with an internal compiler error.
   type(axis_object), intent(inout) :: second !< Secondary axis.
   type(axis_object), intent(in)    :: first  !< Primary axis.
   type(expression_object), intent(in), optional :: maps(:) !< Maps (`via`), absent for the same axis.
   integer(I4P),      intent(in)    :: k      !< Forward map index.
   real(R8P),         intent(in)    :: npx    !< Axis length [px].
   class(expression_host), intent(inout), optional :: host !< Interpreter of the maps.
   type(axis_object)                :: probe  !< Secondary axis over the mapped range.
   type(tic_item), allocatable      :: items(:) !< The mapped primary ticks.
   integer(I4P)                     :: n      !< Mapped primary ticks.
   real(R8P)                        :: a      !< Mapped start.
   real(R8P)                        :: b      !< Mapped end.
   real(R8P)                        :: v      !< A tick at its primary value.
   integer(I4P)                     :: t      !< Tick counter.

   second%tight = .true.
   second%min_fixed = .false.
   second%max_fixed = .false.
   call second%setup(min(first%lo, first%hi), max(first%lo, first%hi), .true., npx)
   second%lo = first%lo
   second%hi = first%hi
   second%log = first%log
   if (.not. present(maps)) return
   a = maps(k)%value_at(first%lo, host=host)
   b = maps(k)%value_at(first%hi, host=host)
   if (.not. (ieee_is_finite(a) .and. ieee_is_finite(b)) .or. a == b) return
   probe = second
   probe%tight = .true.
   probe%log = .false.
   if (second%tics%mode == TICS_AUTO .and. second%tics%series .and. .not. second%tics%has_list() .and. &
       .not. first%log) then
      ! automatic ticks, as gnuplot 6.0: at the automatic ticks of the primary range (whatever its own tics), each
      ! labelled by its mapped value in the secondary axis' format
      call probe%setup(min(first%lo, first%hi), max(first%lo, first%hi), .true., npx)
      if (allocated(second%ticks)) deallocate(second%ticks)
      allocate(second%ticks(0))
      if (.not. allocated(probe%ticks)) return
      ! the mapped primary ticks, labelled by the secondary axis as an explicit list
      allocate(items(count(probe%ticks%major)))
      n = 0_I4P
      do t = 1_I4P, size(probe%ticks, kind=I4P)
         if (.not. probe%ticks(t)%major) cycle
         v = maps(k)%value_at(probe%ticks(t)%value, host=host)
         if (.not. ieee_is_finite(v)) cycle
         n = n + 1_I4P
         items(n)%value = v
         items(n)%major = .true.
         items(n)%labelled = .false.
         items(n)%label = ''
      enddo
      if (n == 0_I4P) return
      do t = 1_I4P, size(probe%ticks, kind=I4P)
         if (probe%ticks(t)%major) cycle
         call push(second%ticks, tick_object(value=probe%ticks(t)%value, major=.false., label='', sup=''))
      enddo
      ! the same probe labels them (a second local axis: nvfortran 26.9 stops with an internal compiler error)
      probe = second
      probe%tight = .true.
      probe%log = .false.
      call probe%tics%set_list(items(1:n), .false.)
      call probe%setup(min(a, b), max(a, b), .true., npx)
      if (.not. allocated(probe%ticks)) return
      do t = 1_I4P, size(probe%ticks, kind=I4P)
         v = maps(k + 1_I4P)%value_at(probe%ticks(t)%value, host=host)
         if (.not. ieee_is_finite(v)) cycle
         call push(second%ticks, tick_object(value=v, major=.true., label=probe%ticks(t)%label, &
                                             sup=probe%ticks(t)%sup))
      enddo
      return
   endif
   call probe%setup(min(a, b), max(a, b), .true., npx)
   if (allocated(second%ticks)) deallocate(second%ticks)
   allocate(second%ticks(0))
   if (.not. allocated(probe%ticks)) return
   do t = 1_I4P, size(probe%ticks, kind=I4P)
      v = maps(k + 1_I4P)%value_at(probe%ticks(t)%value, host=host)
      if (.not. ieee_is_finite(v)) cycle
      if (v < min(first%lo, first%hi) - 1.0e-9_R8P * abs(first%hi - first%lo) .or. &
          v > max(first%lo, first%hi) + 1.0e-9_R8P * abs(first%hi - first%lo)) cycle
      call push(second%ticks, tick_object(value=v, major=probe%ticks(t)%major, label=probe%ticks(t)%label, &
                                          sup=probe%ticks(t)%sup))
   enddo
   endsubroutine linked_axis


   subroutine nonlinear_axis(axis, maps, k, npx, dmin, dmax, found, host)
   !< `axis` made nonlinear (gnuplot `set nonlinear`): placed linearly in the values of `maps(k)` (f, the hidden axis),
   !< `maps(k + 1)` (g) its inverse. The hidden axis takes the mapped data and ends and its own automatic range; the
   !< axis ends are g of its ends. Automatic ticks sit at the hidden axis' automatic ticks, labelled by g of them (as
   !< gnuplot 6.0: `via sqrt(x)` over [0:100] reads 0, 4, 16, ...), other ticks (a step, a list) are in the axis' own
   !< values. The map is a table (`map_*` of axis_object): g sampled uniformly over the hidden range, the edges of an
   !< undefined part (a broken axis) found by bisection, the ticks exact. One local axis_object (nvfortran 26.9).
   type(axis_object),       intent(inout) :: axis    !< Axis.
   type(expression_object), intent(in)    :: maps(:) !< Maps: f at k, g at k + 1.
   integer(I4P),            intent(in)    :: k       !< Forward map index.
   real(R8P),               intent(in)    :: npx     !< Axis length [px].
   real(R8P),               intent(in)    :: dmin    !< Smallest data value.
   real(R8P),               intent(in)    :: dmax    !< Largest data value.
   logical,                 intent(in)    :: found   !< Any data.
   class(expression_host),  intent(inout), optional :: host !< Interpreter of the maps.
   integer(I4P), parameter                :: N = 2048_I4P !< Table intervals.
   type(axis_object)                      :: probe   !< The hidden axis, then the labeller of the ticks.
   type(tic_item), allocatable            :: items(:) !< Mapped hidden ticks.
   type(tick_object), allocatable         :: ticks(:) !< Ticks of the axis.
   real(R8P), allocatable                 :: tu(:)   !< Table: unit positions.
   real(R8P), allocatable                 :: tx(:)   !< Table: values.
   real(R8P)                              :: hlo     !< Hidden start.
   real(R8P)                              :: hhi     !< Hidden end.
   real(R8P)                              :: a       !< Mapped data start, bisection end.
   real(R8P)                              :: b       !< Mapped data end, bisection end.
   real(R8P)                              :: v       !< A value.
   real(R8P)                              :: h       !< A hidden value.
   integer(I4P)                           :: i       !< Counter.
   integer(I4P)                           :: j       !< Counter.
   integer(I4P)                           :: m       !< Items.
   logical                                :: auto    !< Automatic ticks.
   character(len=:), allocatable          :: message !< set_fixed's problem, none.

   ! the hidden axis: the mapped data and ends, linear
   probe = axis
   probe%log = .false.
   probe%time = .false.
   if (allocated(probe%map_x)) deallocate(probe%map_x, probe%map_u, probe%map_f)
   if (axis%min_fixed) probe%min_user = maps(k)%value_at(axis%min_user, host=host)
   if (axis%max_fixed) probe%max_user = maps(k)%value_at(axis%max_user, host=host)
   if (axis%plot_min_fixed) probe%plot_min = maps(k)%value_at(axis%plot_min, host=host)
   if (axis%plot_max_fixed) probe%plot_max = maps(k)%value_at(axis%plot_max, host=host)
   a = 0.0_R8P
   b = 1.0_R8P
   if (found) then
      a = maps(k)%value_at(dmin, host=host)
      b = maps(k)%value_at(dmax, host=host)
   endif
   if (.not. (ieee_is_finite(a) .and. ieee_is_finite(b))) return
   call probe%setup(min(a, b), max(a, b), found, npx)
   auto = axis%tics%mode == TICS_AUTO .and. axis%tics%series .and. .not. axis%tics%has_list()
   ! the hidden step: between the first two major ticks
   h = huge(1.0_R8P)
   if (allocated(probe%ticks)) then
      j = 0_I4P
      do i = 1_I4P, size(probe%ticks, kind=I4P)
         if (.not. probe%ticks(i)%major) cycle
         if (j > 0_I4P) then
            h = abs(probe%ticks(i)%value - probe%ticks(j)%value)
            exit
         endif
         j = i
      enddo
   endif
   if (auto .and. h < 1.0_R8P) then
      ! gnuplot's computed ticks of a nonlinear axis: a hidden step of 1 at least (gen_tics)
      call probe%tics%set_fixed('1', '', '', message)
      call probe%setup(min(a, b), max(a, b), found, npx)
   endif
   hlo = probe%lo
   hhi = probe%hi
   if (hlo == hhi) return
   a = maps(k + 1_I4P)%value_at(hlo, host=host)
   b = maps(k + 1_I4P)%value_at(hhi, host=host)
   if (.not. (ieee_is_finite(a) .and. ieee_is_finite(b))) return
   axis%lo = a
   axis%hi = b
   ! ticks
   allocate(ticks(0))
   if (auto .and. allocated(probe%ticks)) then
      allocate(items(size(probe%ticks)))
      m = 0_I4P
      do i = 1_I4P, size(probe%ticks, kind=I4P)
         v = maps(k + 1_I4P)%value_at(probe%ticks(i)%value, host=host)
         if (.not. ieee_is_finite(v)) cycle
         if (.not. probe%ticks(i)%major) then
            call push(ticks, tick_object(value=v, major=.false., label='', sup=''))
            cycle
         endif
         m = m + 1_I4P
         items(m)%value = v
         items(m)%major = .true.
         items(m)%labelled = .false.
         items(m)%label = ''
      enddo
      if (m > 0_I4P) then
         ! the axis labels them, as an explicit list
         probe = axis
         probe%log = .false.
         probe%time = .false.
         probe%tight = .true.
         call probe%tics%set_list(items(1:m), .false.)
         call probe%setup(min(axis%lo, axis%hi), max(axis%lo, axis%hi), .true., npx)
         if (allocated(probe%ticks)) then
            do i = 1_I4P, size(probe%ticks, kind=I4P)
               call push(ticks, probe%ticks(i))
            enddo
         endif
      endif
   else
      ! the axis' own ticks, in its values, over its range
      probe = axis
      probe%log = .false.
      probe%tight = .true.
      probe%min_fixed = .true.
      probe%max_fixed = .true.
      probe%plot_min_fixed = .false.
      probe%plot_max_fixed = .false.
      probe%min_user = axis%lo
      probe%max_user = axis%hi
      probe%reverse = .false.
      call probe%setup(min(axis%lo, axis%hi), max(axis%lo, axis%hi), .true., npx)
      if (allocated(probe%ticks)) then
         do i = 1_I4P, size(probe%ticks, kind=I4P)
            if (ieee_is_finite(maps(k)%value_at(probe%ticks(i)%value, host=host))) call push(ticks, probe%ticks(i))
         enddo
      endif
   endif
   axis%ticks = ticks
   ! the table: g sampled uniformly over the hidden range, the edges of undefined parts, the ticks exactly
   allocate(tu(0), tx(0))
   do i = 0_I4P, N
      h = hlo + real(i, R8P) / real(N, R8P) * (hhi - hlo)
      tu = [tu, real(i, R8P) / real(N, R8P)]
      tx = [tx, maps(k + 1_I4P)%value_at(h, host=host)]
   enddo
   do i = 1_I4P, N
      if (ieee_is_finite(tx(i)) .eqv. ieee_is_finite(tx(i + 1_I4P))) cycle
      ! bisection for the last defined hidden value on the defined side
      a = tu(i)
      b = tu(i + 1_I4P)
      do j = 1_I4P, 60_I4P
         h = 0.5_R8P * (a + b)
         v = maps(k + 1_I4P)%value_at(hlo + h * (hhi - hlo), host=host)
         if (ieee_is_finite(v) .eqv. ieee_is_finite(tx(i))) then
            a = h
         else
            b = h
         endif
      enddo
      h = merge(a, b, ieee_is_finite(tx(i)))
      tu = [tu, h]
      tx = [tx, maps(k + 1_I4P)%value_at(hlo + h * (hhi - hlo), host=host)]
   enddo
   do i = 1_I4P, size(ticks, kind=I4P)
      h = (maps(k)%value_at(ticks(i)%value, host=host) - hlo) / (hhi - hlo)
      if (.not. ieee_is_finite(h) .or. h < 0.0_R8P .or. h > 1.0_R8P) cycle
      tu = [tu, h]
      tx = [tx, ticks(i)%value]
   enddo
   ! sorted by unit position (insertion: the table is nearly sorted)
   do i = 2_I4P, size(tu, kind=I4P)
      a = tu(i)
      b = tx(i)
      j = i - 1_I4P
      do while (j >= 1_I4P)
         if (tu(j) <= a) exit
         tu(j + 1_I4P) = tu(j)
         tx(j + 1_I4P) = tx(j)
         j = j - 1_I4P
      enddo
      tu(j + 1_I4P) = a
      tx(j + 1_I4P) = b
   enddo
   axis%map_u = tu
   axis%map_x = tx
   axis%map_f = tx
   v = ieee_value(1.0_R8P, ieee_quiet_nan)
   do i = 1_I4P, size(tx, kind=I4P)
      if (ieee_is_finite(tx(i))) then
         v = tx(i)
      elseif (ieee_is_finite(v)) then
         axis%map_f(i) = v
      endif
   enddo
   ! a leading undefined part takes the first defined value
   do i = size(tx, kind=I4P), 1_I4P, -1_I4P
      if (ieee_is_finite(tx(i))) v = tx(i)
      if (.not. ieee_is_finite(axis%map_f(i))) axis%map_f(i) = v
   enddo
   axis%map_sign = merge(1.0_R8P, -1.0_R8P, axis%hi >= axis%lo)
   ! only the ticks the map places
   if (size(axis%ticks) > 0) axis%ticks = pack(axis%ticks, ieee_is_finite(axis%to_unit(axis%ticks%value)))
   endsubroutine nonlinear_axis


   pure function chart_key_width(backend, labels, font_size) result(width)
   !< Width of a chart key [px]: the widest entry, a gap, the sample.
   class(backend_object), intent(in) :: backend   !< Output device.
   character(len=*),      intent(in) :: labels(:) !< Entries.
   real(R8P),             intent(in) :: font_size !< Font size [px].
   real(R8P)                         :: width     !< Width [px].
   integer(I4P)                      :: k         !< Counter.

   width = 0.0_R8P
   do k = 1_I4P, size(labels, kind=I4P)
      width = max(width, backend%text_width(trim(labels(k)), '', font_size))
   enddo
   width = width + font_size + GAP + SAMPLE_LENGTH * font_size + GAP
   endfunction chart_key_width


   subroutine chart_key(backend, right, top, labels, colors, density, font_size)
   !< A chart key at the top right: an entry per label, a filled sample in its color on the right of its text.
   class(backend_object), intent(inout) :: backend   !< Output device.
   real(R8P),             intent(in)    :: right     !< Key right side [px].
   real(R8P),             intent(in)    :: top       !< Key top [px].
   character(len=*),      intent(in)    :: labels(:) !< Entries.
   character(len=*),      intent(in)    :: colors(:) !< Sample colors.
   real(R8P),             intent(in)    :: density   !< Sample opacity.
   real(R8P),             intent(in)    :: font_size !< Font size [px].
   real(R8P)                            :: yk        !< Row centre [px].
   integer(I4P)                         :: k         !< Counter.

   do k = 1_I4P, size(labels, kind=I4P)
      if (len_trim(labels(k)) == 0) cycle
      yk = top + GAP + (real(k, R8P) - 0.5_R8P) * LINE_HEIGHT * font_size
      call backend%polygon([right - SAMPLE_LENGTH * font_size, right, right, right - SAMPLE_LENGTH * font_size], &
                           [yk + 0.35_R8P * font_size, yk + 0.35_R8P * font_size, yk - 0.35_R8P * font_size, &
                            yk - 0.35_R8P * font_size], trim(colors(k)), density, 'none', 0.0_R8P)
      call backend%text(right - SAMPLE_LENGTH * font_size - GAP, yk + 0.35_R8P * font_size, trim(labels(k)), 'end')
   enddo
   endsubroutine chart_key

endmodule foresight_axes_layout
