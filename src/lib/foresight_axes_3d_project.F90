!< foresight_axes_3d_project, 3D titles, coordinate placement, hidden3d quads, 3D key metrics and projection.
module foresight_axes_3d_project
!< foresight_axes_3d_project, 3D titles, coordinate placement, hidden3d quads, 3D key metrics and projection.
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
public :: draw_titles_at3d
public :: view3d_label_offset
public :: view3d_place
public :: view3d_shape
public :: hidden_quads
public :: key3d_metrics
public :: map_key_entries
public :: key3d_origin
public :: view3d_zextent
public :: point_in_xy
public :: axis_middle
public :: corner_index
public :: corner_heights
public :: view3d_project
public :: project_series

contains
   subroutine draw_titles_at3d(self, backend, f, raw, font_size)
   !< The titles placed `at beginning|end` of 3D surfaces (gnuplot's attach_title_to_plot): beside the first or the last
   !< point in range of the series' first scan (gnuplot's first iso-curve), projected by the view `f`.
   class(axes_state),    intent(in)    :: self      !< Panel.
   class(backend_object), intent(inout) :: backend   !< Output device.
   type(view3d_frame),    intent(in)    :: f         !< The view.
   type(series_object),   intent(in)    :: raw(:)    !< Series before their projection.
   real(R8P),             intent(in)    :: font_size !< Font size [px].
   real(R8P)                            :: p(2)      !< Title anchor [px].
   integer(I4P)                         :: s         !< Series counter.
   integer(I4P)                         :: i         !< Point counter.
   integer(I4P)                         :: i1, i2    !< First scan.
   integer(I4P)                         :: step      !< Search direction.
   logical                              :: found     !< A point in range.
   character(len=5)                     :: anchor    !< Title anchor: start or end.

   do s = 1_I4P, size(raw, kind=I4P)
      if (raw(s)%title_at /= 1_I4P .and. raw(s)%title_at /= 2_I4P) cycle
      if (len(raw(s)%title) == 0 .or. .not. allocated(raw(s)%z)) cycle
      if (size(raw(s)%z) == 0) cycle
      i1 = 1_I4P
      i2 = size(raw(s)%z, kind=I4P)
      if (allocated(raw(s)%scans)) then
         if (size(raw(s)%scans, 2) > 0) then
            i1 = raw(s)%scans(1, 1)
            i2 = raw(s)%scans(2, 1)
         endif
      endif
      step = merge(-1_I4P, 1_I4P, raw(s)%title_at == 2_I4P)
      found = .false.
      do i = merge(i2, i1, step < 0_I4P), merge(i1, i2, step < 0_I4P), step
         found = ieee_is_finite(raw(s)%x(i)) .and. ieee_is_finite(raw(s)%y(i)) .and. ieee_is_finite(raw(s)%z(i))
         if (found) found = in_range(self%xaxis, raw(s)%x(i)) .and. in_range(self%yaxis, raw(s)%y(i)) .and. &
                            in_range(self%zaxis, raw(s)%z(i))
         if (found) exit
      enddo
      if (.not. found) cycle
      p = view3d_page(f, view3d_xyz(f, raw(s)%x(i), raw(s)%y(i), raw(s)%z(i)), truncate=.true.)
      select case (raw(s)%title_justify)
      case (1_I4P)
         anchor = 'start'
      case (2_I4P)
         anchor = 'end'
      case default
         anchor = trim(merge('end  ', 'start', raw(s)%title_at == 1_I4P))
      endselect
      backend%literal = self%key_plain .or. raw(s)%title_plain
      call backend%text(p(1), p(2) + 0.35_R8P * font_size, raw(s)%title, trim(anchor))
      backend%literal = .false.
   enddo
   endsubroutine draw_titles_at3d


   pure subroutine view3d_label_offset(f, label, canvas, xaxis, yaxis, zaxis)
   !< A label's offset in axis or graph units (`first`, `graph`) in a 3D view, gnuplot's map3d_position_r: the projected
   !< distance from their origin (graph 0: the axis minima, first 0: the value 0, z in the system of y) moved into its
   !< position (screen fractions, view3d_place's), truncated to gnuplot's svg units (1/100 px). gnuplot refuses those
   !< systems mixed with `screen` or `character` ones: their part is dropped. Screen units rounded into the position
   !< too; character ones stay with the label.
   type(view3d_frame), intent(in)    :: f         !< The view.
   type(label_object), intent(inout) :: label     !< Label, its position projected already.
   real(R8P),          intent(in)    :: canvas(2) !< Page width and height [px].
   type(axis_object),  intent(in)    :: xaxis     !< x axis.
   type(axis_object),  intent(in)    :: yaxis     !< y axis.
   type(axis_object),  intent(in)    :: zaxis     !< z axis.
   type(place_object)                :: e         !< The offset's end.
   type(place_object)                :: o         !< Its origin.
   real(R8P)                         :: d(2)      !< Projected distance [px, y upward].
   logical                           :: plot(2)   !< Each coordinate in plot systems.
   integer(I4P)                      :: c         !< Coordinate.

   do c = 1_I4P, 2_I4P
      plot(c) = label%offset_system(c) == 'first' .or. label%offset_system(c) == 'graph' .or. &
                label%offset_system(c) == 'second'
   enddo
   ! screen units rounded to gnuplot's svg units (map3d_getposition's + 0.5), into the position
   do c = 1_I4P, 2_I4P
      if (label%offset_system(c) /= 'screen') cycle
      d(c) = aint(label%offset(c) * (canvas(c) * 100.0_R8P - 1.0_R8P) + sign(0.5_R8P, label%offset(c))) / 100.0_R8P
      if (c == 1_I4P) then
         label%at%x = label%at%x + d(c) / canvas(c)
      else
         label%at%y = label%at%y + d(c) / canvas(c)
      endif
      label%offset(c) = 0.0_R8P
      label%offset_system(c) = 'character'
   enddo
   if (.not. any(plot)) return
   if (.not. all(plot)) then
      do c = 1_I4P, 2_I4P
         if (plot(c)) label%offset(c) = 0.0_R8P
      enddo
      return
   endif
   e = place_object(x=label%offset(1), y=label%offset(2), z=0.0_R8P, sx=label%offset_system(1), &
                    sy=label%offset_system(2), sz=label%offset_system(2))
   if (e%sx == 'second') e%sx = 'first'
   if (e%sy == 'second') e%sy = 'first'
   if (e%sz == 'second') e%sz = 'first'
   o = e
   o%x = 0.0_R8P
   o%y = 0.0_R8P
   e = view3d_place(f, e, canvas, xaxis, yaxis, zaxis)
   o = view3d_place(f, o, canvas, xaxis, yaxis, zaxis)
   d = aint([(e%x - o%x) * canvas(1), (e%y - o%y) * canvas(2)] * 100.0_R8P) / 100.0_R8P
   label%at%x = label%at%x + d(1) / canvas(1)
   label%at%y = label%at%y + d(2) / canvas(2)
   label%offset = 0.0_R8P
   label%offset_system = 'character'
   endsubroutine view3d_label_offset


   pure function view3d_place(f, p, canvas, xaxis, yaxis, zaxis, solid) result(q)
   !< The position `p` of an annotation in a 3D view as screen fractions (gnuplot's map3d_position): page systems
   !< (`screen`, `character`) as they are; else x, y and z in axis values (`graph`: fractions of the axes; `screen` and
   !< `character` along a projected one read as graph fractions) projected by the view. In the xz and yz projections a
   !< flat position (x and y graph fractions, z 0 in the graph system) is read on the projection plane, gnuplot's:
   !< horizontally along z, vertically along x (xz) or y (yz); not the vertices of a polygon (`solid`).
   type(view3d_frame), intent(in)           :: f         !< The view.
   type(place_object), intent(in)           :: p         !< Position.
   real(R8P),          intent(in)           :: canvas(2) !< Page width and height [px].
   type(axis_object),  intent(in)           :: xaxis     !< x axis.
   type(axis_object),  intent(in)           :: yaxis     !< y axis.
   type(axis_object),  intent(in)           :: zaxis     !< z axis.
   logical,            intent(in), optional :: solid     !< A polygon vertex.
   type(place_object)                       :: q         !< Position on the page.
   real(R8P)                                :: px(2)     !< Page position [px].
   type(place_object)                       :: r         !< The position read on the projection plane.
   logical                                  :: flat      !< A flat position in a projection.

   q = p
   if ((p%sx == 'screen' .or. p%sx == 'character') .and. (p%sy == 'screen' .or. p%sy == 'character')) return
   flat = f%projection /= 0_I4P .and. p%sx == 'graph' .and. p%sy == 'graph' .and. p%sz == 'graph' .and. &
          p%z == 0.0_R8P
   if (present(solid)) flat = flat .and. .not. solid
   if (flat) then
      r = p
      r%z = p%x
      if (f%projection == 1_I4P) then
         r%x = p%y
         r%y = 0.0_R8P
      else
         r%x = 0.0_R8P
      endif
      px = view3d_page(f, view3d_xyz(f, value3(r%x, r%sx, xaxis), value3(r%y, r%sy, yaxis), &
                                     value3(r%z, r%sz, zaxis)), truncate=.true.)
   else
      px = view3d_page(f, view3d_xyz(f, value3(p%x, p%sx, xaxis), value3(p%y, p%sy, yaxis), &
                                     value3(p%z, p%sz, zaxis)), truncate=.true.)
   endif
   q%x = px(1) / canvas(1)
   q%y = 1.0_R8P - px(2) / canvas(2)
   q%sx = 'screen'
   q%sy = 'screen'
   contains
      pure function value3(v, system, axis) result(a)
      !< An axis value of the coordinate `v` in its `system`.
      real(R8P),         intent(in) :: v      !< Coordinate.
      character(len=*),  intent(in) :: system !< System.
      type(axis_object), intent(in) :: axis   !< Its axis.
      real(R8P)                     :: a      !< Axis value.

      select case (trim(system))
      case ('first', 'second')
         a = v
      case default
         if (axis%log) then
            a = 10.0_R8P ** (log10(axis%lo) + v * (log10(axis%hi) - log10(axis%lo)))
         else
            a = axis%lo + v * (axis%hi - axis%lo)
         endif
      endselect
      endfunction value3
   endfunction view3d_place


   pure subroutine view3d_shape(f, shape, canvas, xaxis, yaxis, zaxis, scale)
   !< An object of a 3D view on the page: its points projected (view3d_place), a circle's radius in x units scaled as
   !< gnuplot's (its radius_scaler: the x axis length on the page at the view `scale`); in screen fractions.
   type(view3d_frame), intent(in)    :: f         !< The view.
   type(shape_object), intent(inout) :: shape     !< Object.
   real(R8P),          intent(in)    :: canvas(2) !< Page width and height [px].
   type(axis_object),  intent(in)    :: xaxis     !< x axis.
   type(axis_object),  intent(in)    :: yaxis     !< y axis.
   type(axis_object),  intent(in)    :: zaxis     !< z axis.
   real(R8P),          intent(in)    :: scale     !< View scale.
   integer(I4P)                      :: k         !< Point counter.

   if (allocated(shape%points)) then
      do k = 1_I4P, size(shape%points, kind=I4P)
         shape%points(k) = view3d_place(f, shape%points(k), canvas, xaxis, yaxis, zaxis, &
                                        solid=shape%kind == 'polygon')
      enddo
   endif
   if (shape%size%sx == 'first' .or. shape%size%sx == 'second') then
      shape%size%x = shape%size%x * f%xscaler * scale / (xaxis%hi - xaxis%lo) * 0.01_R8P / canvas(1)
      shape%size%sx = 'screen'
   endif
   if (shape%size%sy == 'first' .or. shape%size%sy == 'second') then
      shape%size%y = shape%size%y * f%xscaler * scale / (xaxis%hi - xaxis%lo) * 0.01_R8P / canvas(2)
      shape%size%sy = 'screen'
   endif
   shape%clip = .false.
   endsubroutine view3d_shape


   subroutine hidden_quads(raw, f, series, qx, qy, depth, color, lw)
   !< The quadrangles of the grid surfaces of a 3D view with `set hidden3d` (lines and linespoints of a grid: the first
   !< `grid_scans` scans, of one length), each to be filled with the page color and stroked, painted from the farthest
   !< (`depth` the mean view z of its corners, the nearest largest): gnuplot's hidden3d by a painter's algorithm. A
   !< quadrangle facing away (clockwise on the page, the scans in gnuplot's order, data ones last first) takes the
   !< surface's underside color (`back_color`, the linetype after its own). A quadrangle with a corner undefined or
   !< outside the box is dropped. The projected lines of those surfaces are emptied in `series` (their key kept).
   type(series_object),            intent(in)    :: raw(:)    !< Series as given.
   type(view3d_frame),             intent(in)    :: f         !< The view.
   type(series_object),            intent(inout) :: series(:) !< Projected series.
   real(R8P), allocatable,         intent(out)   :: qx(:,:)   !< Page abscissae (4, quadrangle) [px].
   real(R8P), allocatable,         intent(out)   :: qy(:,:)   !< Page ordinates.
   real(R8P), allocatable,         intent(out)   :: depth(:)  !< Depths.
   character(len=24), allocatable, intent(out)   :: color(:)  !< Line colors.
   real(R8P), allocatable,         intent(out)   :: lw(:)     !< Line widths [px].
   real(R8P)                                     :: lo(3)     !< Box start (linear spaces).
   real(R8P)                                     :: hi(3)     !< Box end.
   real(R8P)                                     :: v(3, 4)   !< Corners in the view.
   real(R8P)                                     :: p(3)      !< A corner (linear spaces).
   real(R8P)                                     :: page(2)   !< A page position.
   real(R8P)                                     :: area      !< Twice the signed area on the page (y up).
   integer(I4P)                                  :: s         !< Series counter.
   integer(I4P)                                  :: nscan     !< Grid scans.
   integer(I4P)                                  :: npts      !< Points per scan.
   integer(I4P)                                  :: i, j, c   !< Counters.
   integer(I4P)                                  :: n         !< Quadrangles.
   integer(I4P)                                  :: idx(4)    !< Corner points.
   integer(I4P)                                  :: j1, j2    !< Scans of a quadrangle (gnuplot's order).
   logical                                       :: ok        !< A drawable quadrangle.

   lo = [min(f%x(1), f%x(2)), min(f%y(1), f%y(2)), min(f%z(1), f%z(2))]
   hi = [max(f%x(1), f%x(2)), max(f%y(1), f%y(2)), max(f%z(1), f%z(2))]
   n = 0_I4P
   do s = 1_I4P, size(raw, kind=I4P)
      call grid_of(raw(s), nscan, npts, ok)
      if (ok) n = n + (nscan - 1_I4P) * (npts - 1_I4P)
   enddo
   allocate(qx(4, n), qy(4, n), depth(n), color(n), lw(n))
   n = 0_I4P
   do s = 1_I4P, size(raw, kind=I4P)
      call grid_of(raw(s), nscan, npts, ok)
      if (.not. ok) cycle
      series(s)%x = ieee_value(1.0_R8P, ieee_quiet_nan) + 0.0_R8P * series(s)%x
      series(s)%y = series(s)%x
      do j = 1_I4P, nscan - 1_I4P
         ! gnuplot's order of the scans: a data item's last first
         if (raw(s)%data_scans) then
            j1 = nscan + 1_I4P - j
            j2 = nscan - j
         else
            j1 = j
            j2 = j + 1_I4P
         endif
         do i = 1_I4P, npts - 1_I4P
            idx = [raw(s)%scans(1, j1) + i - 1_I4P, raw(s)%scans(1, j1) + i, raw(s)%scans(1, j2) + i, &
                   raw(s)%scans(1, j2) + i - 1_I4P]
            ok = .true.
            do c = 1_I4P, 4_I4P
               p = [view3d_lin(raw(s)%x(idx(c)), f%log(1)), view3d_lin(raw(s)%y(idx(c)), f%log(2)), &
                    view3d_lin(raw(s)%z(idx(c)), f%log(3))]
               if (.not. all(ieee_is_finite(p))) then
                  ok = .false.
                  exit
               endif
               if (any(p < lo - 1.0e-12_R8P * (hi - lo)) .or. any(p > hi + 1.0e-12_R8P * (hi - lo))) then
                  ok = .false.
                  exit
               endif
               v(:, c) = view3d_xyz(f, p(1), p(2), p(3), linear=.true.)
            enddo
            if (.not. ok) cycle
            n = n + 1_I4P
            do c = 1_I4P, 4_I4P
               page = view3d_page(f, v(:, c), truncate=.true.)
               qx(c, n) = page(1)
               qy(c, n) = page(2)
            enddo
            depth(n) = 0.25_R8P * sum(v(3, :))
            area = 0.0_R8P
            do c = 1_I4P, 4_I4P
               area = area + v(1, c) * v(2, modulo(c, 4_I4P) + 1_I4P) - v(1, modulo(c, 4_I4P) + 1_I4P) * v(2, c)
            enddo
            color(n) = raw(s)%style%color
            if (area < 0.0_R8P .and. allocated(raw(s)%back_color)) color(n) = raw(s)%back_color
            lw(n) = raw(s)%style%linewidth
         enddo
      enddo
   enddo
   qx = qx(:, 1:n)
   qy = qy(:, 1:n)
   depth = depth(1:n)
   color = color(1:n)
   lw = lw(1:n)
   contains
      pure subroutine grid_of(one, nsc, np, yes)
      !< Whether `one` is a grid surface drawn by hidden3d: lines or linespoints, its grid scans of one length.
      type(series_object), intent(in)  :: one !< Series.
      integer(I4P),        intent(out) :: nsc !< Grid scans.
      integer(I4P),        intent(out) :: np  !< Points per scan.
      logical,             intent(out) :: yes !< A grid surface.

      yes = .false.
      nsc = 0_I4P
      np = 0_I4P
      if (.not. allocated(one%z) .or. .not. allocated(one%scans)) return
      if (one%no_surface .or. one%no_hidden) return
      if (.not. any(one%style%with == [WITH_LINES, WITH_LINESPOINTS])) return
      nsc = one%grid_scans
      if (nsc < 2_I4P .or. nsc > size(one%scans, 2)) return
      np = one%scans(2, 1) - one%scans(1, 1) + 1_I4P
      if (np < 2_I4P) return
      yes = all(one%scans(2, 1:nsc) - one%scans(1, 1:nsc) + 1_I4P == np)
      endsubroutine grid_of
   endsubroutine hidden_quads


   pure subroutine key3d_metrics(self, font_size, grid, km)
   !< gnuplot's 3D key metrics (boundary3d, do_3dkey_layout) in its svg terminal units: `km` = the key character width,
   !< an entry's height (the character height), the sample width (4 characters and a tick), a column's width (the longest
   !< title and 4 characters, the sample), the key title's height, the key's width.
   class(axes_state), intent(in)  :: self      !< Panel.
   real(R8P),          intent(in)  :: font_size !< Font size [px].
   integer(I4P),       intent(in)  :: grid(3)   !< Key entries, columns, rows.
   real(R8P),          intent(out) :: km(6)     !< Metrics [units].
   real(R8P)                       :: hchar     !< Character width.
   real(R8P)                       :: vchar     !< Character height.
   real(R8P)                       :: htic      !< Tick length.
   integer(I4P)                    :: longest   !< Longest title [characters].
   integer(I4P)                    :: s         !< Series counter.

   vchar = real(int(font_size * 0.90_R8P * 100.0_R8P + font_size * 0.25_R8P * 100.0_R8P + &
                    font_size * 0.35_R8P * 100.0_R8P, I8P), R8P)
   hchar = real(int(self%key_font%size_px(font_size) * 0.70_R8P * 100.0_R8P, I8P), R8P)
   htic = real(int(vchar, I8P) / 2_I8P, R8P)
   ! the longest title of the surfaces, not of their contour levels (gnuplot's max_ptitl_len, probed: a column of
   ! `x*y` and its levels `      50` is 3 characters wide plus 4, the sample apart)
   longest = 0_I4P
   do s = 1_I4P, size(self%series, kind=I4P)
      if (self%series(s)%contour) cycle
      if (allocated(self%series(s)%title)) longest = max(longest, len_trim(self%series(s)%title, kind=I4P))
   enddo
   km(1) = hchar
   km(2) = vchar
   km(3) = 4.0_R8P * hchar + htic
   km(4) = real(longest + 4_I4P, R8P) * hchar + km(3)
   ! a key title, blanks included (invibeta.dem's "  "), takes its row, as gnuplot's
   km(5) = 0.0_R8P
   if (allocated(self%key_title)) then
      if (len(self%key_title) > 0) km(5) = vchar
   endif
   km(6) = km(4) * real(max(grid(2), 1_I4P) - 1_I4P, R8P) + (hchar + km(3)) + hchar * real(longest + 2_I4P, R8P)
   endsubroutine key3d_metrics


   pure function map_key_entries(self, geo, key_px) result(s3)
   !< gnuplot's 3D key entries of a map view (draw_key's `sample3d`): the key character (0.7 of the key font size), the
   !< sample (4 characters and a tick), no first anchor (the texts place them), the text extent (the longest title and
   !< a character).
   class(axes_state), intent(in) :: self   !< Panel.
   type(map_geometry), intent(in) :: geo    !< The map's geometry.
   real(R8P),          intent(in) :: key_px !< Key font size [px].
   real(R8P)                      :: s3(5)  !< Entries [px].
   integer(I4P)                   :: longest !< Longest title [characters].
   integer(I4P)                   :: s      !< Series counter.

   longest = 0_I4P
   do s = 1_I4P, size(self%series, kind=I4P)
      if (allocated(self%series(s)%title)) longest = max(longest, len_trim(self%series(s)%title, kind=I4P))
   enddo
   s3(1) = real(int(key_px * 70.0_R8P, I8P), R8P) * 0.01_R8P
   s3(2) = 4.0_R8P * s3(1) + geo%vtic
   s3(3) = -huge(1.0_R8P)
   s3(4) = 0.0_R8P
   s3(5) = s3(1) * real(longest + 1_I4P, R8P)
   endfunction map_key_entries


   pure subroutine key3d_origin(self, f, km, grid, xinkey, yinkey)
   !< gnuplot's do_3dkey_layout: the anchor of the first key entry (its sample's left, its row's top) [units] in the
   !< plot bounds (gnuplot's page bounds, the key `fixed`): below the plot (`below`), centred by its parts; inside at the
   !< top or bottom, a tick length in, at the left or right; outside at the right or left, a tick length away; `at
   !< screen X,Y`, the key's top at Y and its right edge at X (its centre or left edge with `center`, `left`).
   class(axes_state), intent(in)  :: self    !< Panel.
   type(view3d_frame), intent(in)  :: f       !< The view.
   real(R8P),          intent(in)  :: km(6)   !< Key metrics (key3d_metrics).
   integer(I4P),       intent(in)  :: grid(3) !< Key entries, columns, rows.
   real(R8P),          intent(out) :: xinkey  !< First entry anchor abscissa [units].
   real(R8P),          intent(out) :: yinkey  !< Its ordinate [units].
   real(R8P)                       :: size_left  !< gnuplot's key_size_left.
   real(R8P)                       :: size_right !< gnuplot's key_size_right.
   real(R8P)                       :: height     !< Key height.
   integer(I4P)                    :: longest    !< Longest title [characters].

   longest = nint((km(4) - km(3)) / km(1)) - 4_I4P
   size_left = km(1) * real(longest + 2_I4P, R8P)
   size_right = km(1) + km(3)
   height = km(5) + km(2) * real(grid(3), R8P)
   if (self%key_at) then
      ! `set key at screen X,Y` (GPKEY_USER_PLACEMENT): the key's top at Y, its right edge (centre, left edge) at X
      xinkey = self%key_xy(1) * self%canvas(1) * 100.0_R8P - km(4) * real(max(grid(2), 1_I4P) - 1_I4P, R8P) - &
               size_right - size_left
      if (trim(self%key_h) == 'center') xinkey = xinkey + 0.5_R8P * (km(4) * real(max(grid(2), 1_I4P) - 1_I4P, R8P) &
                                                                      + size_right + size_left)
      if (trim(self%key_h) == 'left') xinkey = self%key_xy(1) * self%canvas(1) * 100.0_R8P
      xinkey = xinkey + size_left
      yinkey = self%key_xy(2) * self%canvas(2) * 100.0_R8P - km(5)
      return
   endif
   associate(xleft => f%bounds(1), xright => f%bounds(2), ybot => f%bounds(3), ytop => f%bounds(4))
      select case (self%key_place())
      case ('bottom')
         xinkey = xleft + aint((xright - xleft) * size_left / (real(max(grid(2), 1_I4P), R8P) * &
                               (size_left + size_right)))
         yinkey = ybot - km(5)
      case ('right')
         xinkey = xright + f%htic + size_left
         yinkey = ytop - f%vtic - km(5)
         if (trim(self%key_v) == 'bottom') yinkey = ybot + f%vtic + height - km(5)
      case ('left')
         xinkey = xleft - f%htic - km(6) + size_left
         yinkey = ytop - f%vtic - km(5)
         if (trim(self%key_v) == 'bottom') yinkey = ybot + f%vtic + height - km(5)
      case default
         if (trim(self%key_v) == 'top') then
            yinkey = ytop - f%vtic - km(5)
         else
            yinkey = ybot + f%vtic + height - km(5)
         endif
         if (trim(self%key_h) == 'left') then
            xinkey = xleft + f%htic + size_left
         else
            xinkey = xright - f%htic - km(6) + size_left
         endif
      endselect
   endassociate
   endsubroutine key3d_origin


   pure subroutine view3d_zextent(series, logarithmic, xaxis, yaxis, zr, found)
   !< The z extent of the 3D `series` (their finite heights, positive ones on a log axis), the autoscaling ones; a point
   !< outside the x or y range set does not count (gnuplot's store_and_update_range: "don't set y range if x is
   !< outrange").
   type(series_object), intent(in)  :: series(:)   !< Series.
   logical,             intent(in)  :: logarithmic !< A log z axis.
   type(axis_object),   intent(in)  :: xaxis       !< x axis.
   type(axis_object),   intent(in)  :: yaxis       !< y axis.
   real(R8P),           intent(out) :: zr(2)       !< Smallest and largest height.
   logical,             intent(out) :: found       !< Any height.
   integer(I4P)                     :: s           !< Series counter.
   integer(I4P)                     :: i           !< Point counter.

   zr = [huge(1.0_R8P), -huge(1.0_R8P)]
   found = .false.
   do s = 1_I4P, size(series, kind=I4P)
      if (.not. allocated(series(s)%z) .or. series(s)%noautoscale) cycle
      do i = 1_I4P, size(series(s)%z, kind=I4P)
         if (.not. ieee_is_finite(series(s)%z(i))) cycle
         if (.not. point_in_xy(series(s), i, xaxis, yaxis)) cycle
         if (logarithmic .and. series(s)%z(i) <= 0.0_R8P) cycle
         zr(1) = min(zr(1), series(s)%z(i))
         zr(2) = max(zr(2), series(s)%z(i))
         found = .true.
      enddo
      ! the tips of 3D vectors (gnuplot's autoscale over both ends)
      if (allocated(series(s)%ztips)) then
         do i = 1_I4P, size(series(s)%ztips, kind=I4P)
            if (.not. ieee_is_finite(series(s)%ztips(i))) cycle
            if (logarithmic .and. series(s)%ztips(i) <= 0.0_R8P) cycle
            zr(1) = min(zr(1), series(s)%ztips(i))
            zr(2) = max(zr(2), series(s)%ztips(i))
            found = .true.
         enddo
      endif
      ! the ends of zerrorfill's errors (gnuplot's zlow, zhigh autoscale z)
      if (allocated(series(s)%zlow) .and. allocated(series(s)%zhigh)) then
         do i = 1_I4P, min(size(series(s)%zlow, kind=I4P), size(series(s)%zhigh, kind=I4P))
            if (.not. point_in_xy(series(s), i, xaxis, yaxis)) cycle
            if (ieee_is_finite(series(s)%zlow(i)) .and. .not. (logarithmic .and. series(s)%zlow(i) <= 0.0_R8P)) then
               zr(1) = min(zr(1), series(s)%zlow(i))
               zr(2) = max(zr(2), series(s)%zlow(i))
               found = .true.
            endif
            if (ieee_is_finite(series(s)%zhigh(i)) .and. .not. (logarithmic .and. series(s)%zhigh(i) <= 0.0_R8P)) then
               zr(1) = min(zr(1), series(s)%zhigh(i))
               zr(2) = max(zr(2), series(s)%zhigh(i))
               found = .true.
            endif
         enddo
      endif
   enddo
   if (.not. found) zr = [-10.0_R8P, 10.0_R8P]
   ! impulses and boxes reach z = 0 on a linear axis (gnuplot's range fiddling)
   if (.not. logarithmic .and. any([(allocated(series(s)%z) .and. any(series(s)%style%with == [WITH_IMPULSES, WITH_BOXES]) &
                                    .and. .not. series(s)%noautoscale, s = 1_I4P, size(series, kind=I4P))])) then
      zr(1) = min(zr(1), 0.0_R8P)
      zr(2) = max(zr(2), 0.0_R8P)
   endif
   endsubroutine view3d_zextent


   pure function point_in_xy(one, i, xaxis, yaxis) result(inside)
   !< Whether point `i` of `one` lies within the x and y ranges set (a point without coordinates counts).
   type(series_object), intent(in) :: one    !< Series.
   integer(I4P),        intent(in) :: i      !< Point.
   type(axis_object),   intent(in) :: xaxis  !< x axis.
   type(axis_object),   intent(in) :: yaxis  !< y axis.
   logical                         :: inside !< Within.

   inside = .true.
   if (allocated(one%x)) then
      if (i <= size(one%x, kind=I4P)) then
         if (ieee_is_finite(one%x(i))) inside = in_set_range(xaxis, one%x(i))
      endif
   endif
   if (.not. inside) return
   if (allocated(one%y)) then
      if (i <= size(one%y, kind=I4P)) then
         if (ieee_is_finite(one%y(i))) inside = in_set_range(yaxis, one%y(i))
      endif
   endif
   endfunction point_in_xy


   pure function axis_middle(axis) result(mid)
   !< The middle of `axis` (in its linear space: the geometric middle of a log axis).
   type(axis_object), intent(in) :: axis !< Axis.
   real(R8P)                     :: mid  !< Middle value.

   if (axis%log) then
      mid = 10.0_R8P ** (0.5_R8P * (log10(axis%lo) + log10(axis%hi)))
   else
      mid = 0.5_R8P * (axis%lo + axis%hi)
   endif
   endfunction axis_middle


   pure function corner_index(v, axis) result(i)
   !< gnuplot's MAP_HEIGHT_X: 2 for a value at the far end of `axis` (beyond 0.9 of it), else 1.
   real(R8P),         intent(in) :: v    !< Value.
   type(axis_object), intent(in) :: axis !< Axis.
   integer(I4P)                  :: i    !< Index.

   i = merge(2_I4P, 1_I4P, (v - axis%lo) / (axis%hi - axis%lo) > 0.9_R8P)
   endfunction corner_index


   pure subroutine corner_heights(series, f, xaxis, yaxis, heights, depths)
   !< The highest and lowest surface points at the xy corners of the box (gnuplot's check_corner_height): the first and
   !< last points of the first and last grid scans of every surface, when they lie on a corner; the base plane else.
   type(series_object), intent(in)  :: series(:)     !< Series as given.
   type(view3d_frame),  intent(in)  :: f             !< The view.
   type(axis_object),   intent(in)  :: xaxis         !< x axis.
   type(axis_object),   intent(in)  :: yaxis         !< y axis.
   real(R8P),           intent(out) :: heights(2, 2) !< Highest point per corner (linear z).
   real(R8P),           intent(out) :: depths(2, 2)  !< Lowest point per corner.
   integer(I4P)                     :: s             !< Series counter.
   integer(I4P)                     :: last          !< Last grid scan.
   integer(I4P)                     :: ends(4)       !< The corner point indices.
   integer(I4P)                     :: e             !< Counter.
   integer(I4P)                     :: i, j          !< Corner indices.
   real(R8P)                        :: z             !< Height (linear).

   heights = f%base_z
   depths = f%base_z
   do s = 1_I4P, size(series, kind=I4P)
      if (.not. allocated(series(s)%z) .or. .not. allocated(series(s)%scans)) cycle
      if (size(series(s)%scans, 2) == 0) cycle
      last = max(1_I4P, series(s)%grid_scans)
      if (series(s)%style%with == WITH_MASK) cycle
      ends = [series(s)%scans(1, 1), series(s)%scans(2, 1), series(s)%scans(1, last), series(s)%scans(2, last)]
      do e = 1_I4P, 4_I4P
         associate(x => series(s)%x(ends(e)), y => series(s)%y(ends(e)), zz => series(s)%z(ends(e)))
            if (.not. (ieee_is_finite(x) .and. ieee_is_finite(y) .and. ieee_is_finite(zz))) cycle
            if (.not. (in_range(xaxis, x) .and. in_range(yaxis, y))) cycle
            if (.not. ((abs(x - xaxis%lo) < 1.0e-8_R8P .or. abs(x - xaxis%hi) < 1.0e-8_R8P) .and. &
                       (abs(y - yaxis%lo) < 1.0e-8_R8P .or. abs(y - yaxis%hi) < 1.0e-8_R8P))) cycle
            z = view3d_lin(zz, f%log(3))
            if (z < min(f%z(1), f%z(2)) .or. z > max(f%z(1), f%z(2))) cycle
            i = corner_index(x, xaxis)
            j = corner_index(y, yaxis)
            heights(i, j) = max(heights(i, j), z)
            depths(i, j) = min(depths(i, j), z)
         endassociate
      enddo
   enddo
   endsubroutine corner_heights


   subroutine view3d_project(series, f, surface, hidden)
   !< The 3D `series` projected on the page by the view `f` (project_series).
   type(series_object), intent(inout) :: series(:) !< Series.
   type(view3d_frame),  intent(in)    :: f         !< The view.
   logical,             intent(in)    :: surface   !< Surfaces drawn.
   logical,             intent(in)    :: hidden    !< `set hidden3d`.
   real(R8P)                          :: lo(3)     !< Box start (linear spaces).
   real(R8P)                          :: hi(3)     !< Box end.
   integer(I4P)                       :: s         !< Series counter.

   lo = [min(f%x(1), f%x(2)), min(f%y(1), f%y(2)), min(f%z(1), f%z(2))]
   hi = [max(f%x(1), f%x(2)), max(f%y(1), f%y(2)), max(f%z(1), f%z(2))]
   do s = 1_I4P, size(series, kind=I4P)
      if (.not. allocated(series(s)%z)) cycle
      if (series(s)%contour_base) then
         ! the base plane may lie out of the z range (gnuplot's base_z below it by default): its contours kept
         call project_series(series(s), f, surface, [lo(1), lo(2), min(lo(3), f%base_z)], &
                             [hi(1), hi(2), max(hi(3), f%base_z)], hidden)
      else
         call project_series(series(s), f, surface, lo, hi, hidden)
      endif
   enddo
   endsubroutine view3d_project


   subroutine project_series(one, f, surface, lo, hi, hidden)
   !< A 3D series projected on the page by the view `f` (gnuplot's map3d_xy, truncated to its terminal units): its x
   !< and y become page coordinates [px] (y negated, for the page axes of render_view3d). Points, dots and labels keep
   !< their points (out of the box `lo`-`hi`: undefined); lines and linespoints are their scans, then the crossing
   !< curves of a data grid (gnuplot's iso-curves), each segment clipped to the box (a segment from inside to outside
   !< ends on the box, one outside altogether is dropped); impulses are segments from z = 0 (clipped to the z range) to
   !< the point. Circles are their centres in the box, the radius made pixels; vectors run from the point to the tip,
   !< clipped to the box (`hidden`, `set hidden3d`: one with an end out of it is dropped, gnuplot's hidden3d edges). The
   !< per point arrays follow their points. `surface` false (`unset surface`) leaves the lines and points undrawn.
   type(series_object), intent(inout) :: one       !< Series.
   type(view3d_frame),  intent(in)    :: f         !< The view.
   logical,             intent(in)    :: surface   !< Surfaces drawn.
   real(R8P),           intent(in)    :: lo(3)     !< Box start (linear spaces).
   real(R8P),           intent(in)    :: hi(3)     !< Box end.
   logical,             intent(in)    :: hidden    !< `set hidden3d`.
   real(R8P), allocatable             :: px(:)     !< Projected abscissae.
   real(R8P), allocatable             :: py(:)     !< Projected ordinates.
   integer(I4P), allocatable          :: origin(:) !< The point each projected one comes from (0: a break).
   real(R8P)                          :: a(3)      !< Segment start (linear).
   real(R8P)                          :: b(3)      !< Segment end.
   real(R8P)                          :: t(2)      !< Clipped parameter range.
   real(R8P)                          :: q(2)      !< A page position [px].
   real(R8P)                          :: v(3)      !< A view position.
   real(R8P)                          :: zb        !< Impulse base.
   integer(I4P)                       :: n         !< Points.
   integer(I4P)                       :: m         !< Projected points.
   integer(I4P)                       :: c         !< Scan counter.
   integer(I4P)                       :: i         !< Point counter.
   integer(I4P)                       :: k         !< Point in a scan.
   integer(I4P)                       :: nscan     !< Grid scans.
   integer(I4P)                       :: npts      !< Points per grid scan.
   integer(I4P)                       :: prev      !< Previous point of a curve.
   logical                            :: open_run  !< The current polyline open at `prev`.
   logical                            :: grid      !< A data grid (scans of one length): crossing curves too.

   n = size(one%x, kind=I4P)
   select case (one%style%with)
   case (WITH_LINES, WITH_LINESPOINTS, WITH_STEPS, WITH_FSTEPS, WITH_HISTEPS)
      allocate(px(4_I4P * n + 8_I4P), py(4_I4P * n + 8_I4P), origin(4_I4P * n + 8_I4P))
      m = 0_I4P
      if ((surface .or. one%contour) .and. .not. one%no_surface) then
         if (allocated(one%scans)) then
            do c = 1_I4P, size(one%scans, 2, kind=I4P)
               call curve(one%scans(1, c), one%scans(2, c), 1_I4P)
            enddo
            ! a grid of scans (data, a library grid; a function's crossing curves are scans already): the crossing
            ! curves, point by point across the scans
            nscan = one%grid_scans
            grid = nscan > 1_I4P .and. nscan == size(one%scans, 2)
            if (grid) then
               npts = one%scans(2, 1) - one%scans(1, 1) + 1_I4P
               grid = all(one%scans(2, 1:nscan) - one%scans(1, 1:nscan) + 1_I4P == npts)
            endif
            if (grid) then
               if (size(px) < m + nscan * npts * 3_I4P + npts) call grow(m + nscan * npts * 3_I4P + npts)
               do k = npts - 1_I4P, 0_I4P, -1_I4P
                  call cross(k, nscan)
               enddo
            endif
         else
            call curve(1_I4P, n, 1_I4P)
         endif
      endif
      call replace(m)
   case (WITH_IMPULSES)
      allocate(px(3_I4P * n + 1_I4P), py(3_I4P * n + 1_I4P), origin(3_I4P * n + 1_I4P))
      m = 0_I4P
      do i = 1_I4P, n
         a = point(i)
         if (.not. all(ieee_is_finite(a))) cycle
         if (a(1) < lo(1) .or. a(1) > hi(1) .or. a(2) < lo(2) .or. a(2) > hi(2)) cycle
         zb = min(max(0.0_R8P, lo(3)), hi(3))
         if (f%log(3)) zb = lo(3)
         b = [a(1), a(2), zb]
         t = [0.0_R8P, 1.0_R8P]
         if (.not. clipped(b, a, t)) cycle
         call put_break
         call put(b + t(1) * (a - b), i)
         call put(b + t(2) * (a - b), i)
      enddo
      call replace(m)
      one%style%with = WITH_LINES
   case (WITH_POINTS, WITH_DOTS, WITH_LABELS)
      allocate(px(n), py(n))
      do i = 1_I4P, n
         a = point(i)
         px(i) = ieee_value(1.0_R8P, ieee_quiet_nan)
         py(i) = px(i)
         if (.not. (surface .and. .not. one%no_surface) .and. one%style%with /= WITH_LABELS) cycle
         if (.not. all(ieee_is_finite(a))) cycle
         if (.not. inbox(a)) cycle
         q = view3d_page(f, view3d_xyz(f, a(1), a(2), a(3), linear=.true.), truncate=.true.)
         px(i) = q(1)
         py(i) = -q(2)
      enddo
      call move_alloc(px, one%x)
      call move_alloc(py, one%y)
   case (WITH_CIRCLES)
      ! the centres as points; the radius in x units made page pixels by the x scale of the view (gnuplot's
      ! radius_scaler: the x axis normalized to -1..1, times the view's scale and xscaler), the circles round on the page
      allocate(px(n), py(n), one%depth(n))
      one%depth = 0.0_R8P
      do i = 1_I4P, n
         a = point(i)
         px(i) = ieee_value(1.0_R8P, ieee_quiet_nan)
         py(i) = px(i)
         if (.not. (surface .and. .not. one%no_surface)) cycle
         if (.not. all(ieee_is_finite(a))) cycle
         if (.not. inbox(a)) cycle
         v = view3d_xyz(f, a(1), a(2), a(3), linear=.true.)
         q = view3d_page(f, v, truncate=.true.)
         px(i) = q(1)
         py(i) = -q(2)
         one%depth(i) = v(3)
      enddo
      if (allocated(one%radius)) then
         where (ieee_is_finite(one%radius)) &
            one%radius = abs(one%radius) * f%scale3d(1) * norm2(f%mat(1, 1:3)) * f%xscaler * 0.01_R8P
      endif
      call move_alloc(px, one%x)
      call move_alloc(py, one%y)
   case (WITH_VECTORS)
      ! each vector from its point to its tip (x + dx, y + dy, z + dz), clipped to the box, both ends projected
      allocate(px(n), py(n), one%depth(n))
      one%depth = 0.0_R8P
      do i = 1_I4P, n
         px(i) = ieee_value(1.0_R8P, ieee_quiet_nan)
         py(i) = px(i)
         if (.not. (surface .and. .not. one%no_surface)) cycle
         if (.not. allocated(one%tips)) cycle
         a = point(i)
         if (allocated(one%ztips)) then
            b = [view3d_lin(one%tips(1, i), f%log(1)), view3d_lin(one%tips(2, i), f%log(2)), &
                 view3d_lin(one%ztips(i), f%log(3))]
         else
            b = [view3d_lin(one%tips(1, i), f%log(1)), view3d_lin(one%tips(2, i), f%log(2)), a(3)]
         endif
         if (.not. (all(ieee_is_finite(a)) .and. all(ieee_is_finite(b)))) cycle
         if (hidden .and. .not. (inbox(a) .and. inbox(b))) cycle
         t = [0.0_R8P, 1.0_R8P]
         if (.not. clipped(a, b, t)) cycle
         v = view3d_xyz(f, a(1) + t(1) * (b(1) - a(1)), a(2) + t(1) * (b(2) - a(2)), a(3) + t(1) * (b(3) - a(3)), &
                        linear=.true.)
         q = view3d_page(f, v)
         px(i) = q(1)
         py(i) = -q(2)
         one%depth(i) = v(3)
         v = view3d_xyz(f, a(1) + t(2) * (b(1) - a(1)), a(2) + t(2) * (b(2) - a(2)), a(3) + t(2) * (b(3) - a(3)), &
                        linear=.true.)
         q = view3d_page(f, v)
         one%tips(1, i) = q(1)
         one%tips(2, i) = -q(2)
         one%depth(i) = min(one%depth(i), v(3))
      enddo
      call move_alloc(px, one%x)
      call move_alloc(py, one%y)
   case default
      ! not drawn in a 3D view yet
      one%x = ieee_value(1.0_R8P, ieee_quiet_nan) + 0.0_R8P * one%x
      one%y = one%x
   endselect
   contains
      function point(j) result(p)
      !< Point `j` of the series in the linear spaces of the axes.
      integer(I4P), intent(in) :: j    !< Point.
      real(R8P)                :: p(3) !< Point.

      p = [view3d_lin(one%x(j), f%log(1)), view3d_lin(one%y(j), f%log(2)), &
           view3d_lin(one%z(j), f%log(3))]
      endfunction point

      function clipped(p1, p2, range) result(visible)
      !< Clip the segment `p1`-`p2` to the box (Liang-Barsky): `range` narrowed to its visible part.
      real(R8P), intent(in)    :: p1(3)    !< Start.
      real(R8P), intent(in)    :: p2(3)    !< End.
      real(R8P), intent(inout) :: range(2) !< Parameter range.
      logical                  :: visible  !< Any part visible.
      real(R8P)                :: d        !< Direction component.
      real(R8P)                :: r        !< Crossing parameter.
      integer(I4P)             :: axis     !< Axis counter.

      visible = .true.
      do axis = 1_I4P, 3_I4P
         d = p2(axis) - p1(axis)
         if (d == 0.0_R8P) then
            if (p1(axis) < lo(axis) .or. p1(axis) > hi(axis)) visible = .false.
            cycle
         endif
         r = (lo(axis) - p1(axis)) / d
         if (d > 0.0_R8P) then
            range(1) = max(range(1), r)
         else
            range(2) = min(range(2), r)
         endif
         r = (hi(axis) - p1(axis)) / d
         if (d > 0.0_R8P) then
            range(2) = min(range(2), r)
         else
            range(1) = max(range(1), r)
         endif
      enddo
      visible = visible .and. range(1) <= range(2)
      endfunction clipped

      function inbox(p) result(yes)
      !< Whether `p` lies in the box.
      real(R8P), intent(in) :: p(3) !< Point.
      logical               :: yes  !< Inside.

      yes = all(p >= lo - 1.0e-12_R8P * (hi - lo)) .and. all(p <= hi + 1.0e-12_R8P * (hi - lo))
      endfunction inbox

      subroutine curve(first, last, step)
      !< The points `first` to `last` (by `step`) of the series as a curve, segment by segment clipped to the box; a
      !< segment with both ends outside is dropped (gnuplot's clip one, not two).
      integer(I4P), intent(in) :: first !< First point.
      integer(I4P), intent(in) :: last  !< Last point.
      integer(I4P), intent(in) :: step  !< Step.
      integer(I4P)             :: j     !< Point counter.

      open_run = .false.
      prev = 0_I4P
      do j = first, last, step
         call segment_to(j)
      enddo
      endsubroutine curve

      subroutine cross(k0, nsc)
      !< The crossing curve through point `k0` (from 0) of each of the `nsc` grid scans, from the last scan.
      integer(I4P), intent(in) :: k0  !< Point within a scan.
      integer(I4P), intent(in) :: nsc !< Scans.
      integer(I4P)             :: j   !< Scan counter.

      open_run = .false.
      prev = 0_I4P
      do j = nsc, 1_I4P, -1_I4P
         call segment_to(one%scans(1, j) + k0)
      enddo
      endsubroutine cross

      subroutine segment_to(j)
      !< Extend the current curve to point `j`.
      integer(I4P), intent(in) :: j  !< Point.
      real(R8P)                :: e(3) !< Point.
      real(R8P)                :: g(3) !< Previous point.

      e = point(j)
      if (.not. all(ieee_is_finite(e))) then
         open_run = .false.
         prev = 0_I4P
         return
      endif
      if (prev == 0_I4P) then
         prev = j
         if (inbox(e)) then
            call put_break
            call put(e, j)
            open_run = .true.
         endif
         return
      endif
      g = point(prev)
      if (inbox(g) .and. inbox(e)) then
         if (.not. open_run) then
            call put_break
            call put(g, prev)
         endif
         call put(e, j)
         open_run = .true.
      elseif (inbox(g) .or. inbox(e)) then
         t = [0.0_R8P, 1.0_R8P]
         if (clipped(g, e, t)) then
            if (.not. open_run) then
               call put_break
               call put(g + t(1) * (e - g), prev)
            endif
            call put(g + t(2) * (e - g), j)
            open_run = inbox(e)
         endif
      else
         open_run = .false.
      endif
      prev = j
      endsubroutine segment_to

      subroutine put(p, j)
      !< Append the projection of `p` (from point `j`).
      real(R8P),    intent(in) :: p(3) !< Point (linear spaces).
      integer(I4P), intent(in) :: j    !< Source point.
      real(R8P)                :: w(2) !< Page position.

      if (m + 1_I4P > size(px)) call grow(2_I4P * size(px) + 8_I4P)
      w = view3d_page(f, view3d_xyz(f, p(1), p(2), p(3), linear=.true.), truncate=.true.)
      m = m + 1_I4P
      px(m) = w(1)
      py(m) = -w(2)
      origin(m) = j
      endsubroutine put

      subroutine put_break
      !< Append a break (unless at the start or after one).
      if (m == 0_I4P) return
      if (origin(m) == 0_I4P) return
      if (m + 1_I4P > size(px)) call grow(2_I4P * size(px) + 8_I4P)
      m = m + 1_I4P
      px(m) = ieee_value(1.0_R8P, ieee_quiet_nan)
      py(m) = px(m)
      origin(m) = 0_I4P
      endsubroutine put_break

      subroutine grow(size_new)
      !< Grow the buffers to `size_new`.
      integer(I4P), intent(in)  :: size_new !< New size.
      real(R8P), allocatable    :: r(:)     !< Buffer.
      integer(I4P), allocatable :: o(:)     !< Buffer.

      if (size_new <= size(px)) return
      allocate(r(size_new))
      r(1:m) = px(1:m)
      call move_alloc(r, px)
      allocate(r(size_new))
      r(1:m) = py(1:m)
      call move_alloc(r, py)
      allocate(o(size_new))
      o(1:m) = origin(1:m)
      call move_alloc(o, origin)
      endsubroutine grow

      subroutine replace(count)
      !< The series' points replaced by the `count` projected ones, its per point arrays following them.
      integer(I4P), intent(in)  :: count !< Projected points.
      integer(I4P), allocatable :: from(:) !< Source points (1 at the breaks).
      character(len=24), allocatable :: colors(:) !< Colors.

      from = max(1_I4P, origin(1:count))
      one%x = px(1:count)
      one%y = py(1:count)
      if (allocated(one%zvalues)) one%zvalues = one%zvalues(from)
      if (allocated(one%colors)) then
         colors = one%colors(from)
         call move_alloc(colors, one%colors)
      endif
      if (allocated(one%point_sizes)) one%point_sizes = one%point_sizes(from)
      if (allocated(one%point_types)) one%point_types = one%point_types(from)
      if (allocated(one%texts)) deallocate(one%texts)
      endsubroutine replace
   endsubroutine project_series

endmodule foresight_axes_3d_project
