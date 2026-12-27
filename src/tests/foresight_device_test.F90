!< foresight_device_test_svg, the SVG device of foresight_device_test, each primitive counted.
module foresight_device_test_svg
!< foresight_device_test_svg, the SVG device of foresight_device_test, each primitive counted: a device of a program's,
!< as a caller of `figure_object%draw` writes one.
use foresight_backend, only : axes_view
use foresight_backend_svg, only : backend_svg
use penf, only : I4P, R8P

implicit none
private
public :: counting_svg, NPRIMS, PRIMS

integer(I4P), parameter :: NPRIMS = 22_I4P !< Primitives counted (text_width and readout_extent are pure).
character(len=16), parameter :: PRIMS(NPRIMS) = [character(len=16) :: 'begin_page', 'end_page', 'begin_axes', &
   'end_axes', 'begin_group', 'end_group', 'rect', 'polyline', 'dots', 'polygon', 'image', 'text', 'begin_plot_area', &
   'end_plot_area', 'data_polyline', 'data_dots', 'data_bars', 'data_polygon', 'data_image', 'readout', 'data_arrows', &
   'data_label'] !< Their names, in the order of `counts`.

type, extends(backend_svg) :: counting_svg
   !< The SVG device, each primitive counted.
   character(len=:), allocatable :: path               !< The file the page is written to.
   integer(I4P)                  :: counts(NPRIMS) = 0_I4P !< Calls of each primitive.
   contains
      procedure, pass(self) :: begin_page
      procedure, pass(self) :: end_page
      procedure, pass(self) :: begin_axes
      procedure, pass(self) :: end_axes
      procedure, pass(self) :: begin_group
      procedure, pass(self) :: end_group
      procedure, pass(self) :: rect
      procedure, pass(self) :: polyline
      procedure, pass(self) :: dots
      procedure, pass(self) :: polygon
      procedure, pass(self) :: image
      procedure, pass(self) :: text
      procedure, pass(self) :: begin_plot_area
      procedure, pass(self) :: end_plot_area
      procedure, pass(self) :: data_polyline
      procedure, pass(self) :: data_dots
      procedure, pass(self) :: data_bars
      procedure, pass(self) :: data_polygon
      procedure, pass(self) :: data_image
      procedure, pass(self) :: readout
      procedure, pass(self) :: data_arrows
      procedure, pass(self) :: data_label
endtype counting_svg

contains
   subroutine begin_page(self, file, width, height, font_size)
   !< Open the page in `path`: `draw` gives no file.
   class(counting_svg), intent(inout) :: self      !< Device.
   character(len=*),    intent(in)    :: file      !< Output file (empty).
   real(R8P),           intent(in)    :: width     !< Page width [px].
   real(R8P),           intent(in)    :: height    !< Page height [px].
   real(R8P),           intent(in)    :: font_size !< Default font size [px].

   self%counts(1) = self%counts(1) + 1_I4P
   if (len(file) > 0) error stop 'foresight_device_test: draw gave a file name'
   call self%backend_svg%begin_page(self%path, width, height, font_size)
   endsubroutine begin_page

   subroutine end_page(self)
   !< Close the page.
   class(counting_svg), intent(inout) :: self !< Device.

   self%counts(2) = self%counts(2) + 1_I4P
   call self%backend_svg%end_page
   endsubroutine end_page

   subroutine begin_axes(self, view)
   !< Open a panel.
   class(counting_svg), intent(inout) :: self !< Device.
   type(axes_view),     intent(in)    :: view !< Panel geometry and axis ranges.

   self%counts(3) = self%counts(3) + 1_I4P
   call self%backend_svg%begin_axes(view)
   endsubroutine begin_axes

   subroutine end_axes(self)
   !< Close the panel.
   class(counting_svg), intent(inout) :: self !< Device.

   self%counts(4) = self%counts(4) + 1_I4P
   call self%backend_svg%end_axes
   endsubroutine end_axes

   subroutine begin_group(self, name, visible, series)
   !< Open a group.
   class(counting_svg), intent(inout)        :: self    !< Device.
   character(len=*),    intent(in)           :: name    !< Group name.
   logical,             intent(in), optional :: visible !< Group shown.
   integer(I4P),        intent(in), optional :: series  !< Series number.

   self%counts(5) = self%counts(5) + 1_I4P
   call self%backend_svg%begin_group(name, visible, series)
   endsubroutine begin_group

   subroutine end_group(self)
   !< Close the group.
   class(counting_svg), intent(inout) :: self !< Device.

   self%counts(6) = self%counts(6) + 1_I4P
   call self%backend_svg%end_group
   endsubroutine end_group

   subroutine rect(self, x, y, width, height, stroke, fill, line_width)
   !< Rectangle [px].
   class(counting_svg), intent(inout) :: self       !< Device.
   real(R8P),           intent(in)    :: x          !< Left side [px].
   real(R8P),           intent(in)    :: y          !< Top side [px].
   real(R8P),           intent(in)    :: width      !< Width [px].
   real(R8P),           intent(in)    :: height     !< Height [px].
   character(len=*),    intent(in)    :: stroke     !< Stroke color.
   character(len=*),    intent(in)    :: fill       !< Fill color.
   real(R8P),           intent(in)    :: line_width !< Stroke width [px].

   self%counts(7) = self%counts(7) + 1_I4P
   call self%backend_svg%rect(x, y, width, height, stroke, fill, line_width)
   endsubroutine rect

   subroutine polyline(self, x, y, color, line_width, dasharray)
   !< Polyline [px].
   class(counting_svg), intent(inout) :: self       !< Device.
   real(R8P),           intent(in)    :: x(:)       !< Abscissae.
   real(R8P),           intent(in)    :: y(:)       !< Ordinates.
   character(len=*),    intent(in)    :: color      !< Stroke color.
   real(R8P),           intent(in)    :: line_width !< Stroke width [px].
   character(len=*),    intent(in)    :: dasharray  !< SVG dash array, empty for solid.

   self%counts(8) = self%counts(8) + 1_I4P
   call self%backend_svg%polyline(x, y, color, line_width, dasharray)
   endsubroutine polyline

   subroutine dots(self, x, y, color, diameter, pt, line_width)
   !< Dots or markers [px].
   class(counting_svg), intent(inout)        :: self       !< Device.
   real(R8P),           intent(in)           :: x(:)       !< Abscissae.
   real(R8P),           intent(in)           :: y(:)       !< Ordinates.
   character(len=*),    intent(in)           :: color      !< Fill color.
   real(R8P),           intent(in)           :: diameter   !< Dot diameter, or marker width [px].
   integer(I4P),        intent(in), optional :: pt         !< gnuplot point type.
   real(R8P),           intent(in), optional :: line_width !< Marker line width [px].

   self%counts(9) = self%counts(9) + 1_I4P
   call self%backend_svg%dots(x, y, color, diameter, pt, line_width)
   endsubroutine dots

   subroutine polygon(self, x, y, fill, opacity, stroke, line_width, ghost)
   !< Filled polygon [px].
   class(counting_svg), intent(inout)        :: self       !< Device.
   real(R8P),           intent(in)           :: x(:)       !< Vertex abscissae.
   real(R8P),           intent(in)           :: y(:)       !< Vertex ordinates.
   character(len=*),    intent(in)           :: fill       !< Fill color.
   real(R8P),           intent(in)           :: opacity    !< Fill opacity.
   character(len=*),    intent(in)           :: stroke     !< Border color.
   real(R8P),           intent(in)           :: line_width !< Border width [px].
   logical,             intent(in), optional :: ghost      !< Unlit cell of a segmented fill.

   self%counts(10) = self%counts(10) + 1_I4P
   call self%backend_svg%polygon(x, y, fill, opacity, stroke, line_width, ghost)
   endsubroutine polygon

   subroutine image(self, x0, y0, x1, y1, rgba)
   !< Raster image [px].
   class(counting_svg), intent(inout) :: self        !< Device.
   real(R8P),           intent(in)    :: x0          !< First corner abscissa.
   real(R8P),           intent(in)    :: y0          !< First corner ordinate.
   real(R8P),           intent(in)    :: x1          !< Opposite corner abscissa.
   real(R8P),           intent(in)    :: y1          !< Opposite corner ordinate.
   integer(I4P),        intent(in)    :: rgba(:,:,:) !< Pixels.

   self%counts(11) = self%counts(11) + 1_I4P
   call self%backend_svg%image(x0, y0, x1, y1, rgba)
   endsubroutine image

   subroutine text(self, x, y, string, anchor, sup, rotate, color)
   !< Text [px].
   class(counting_svg), intent(inout)        :: self   !< Device.
   real(R8P),           intent(in)           :: x      !< Anchor abscissa [px].
   real(R8P),           intent(in)           :: y      !< Anchor ordinate (baseline) [px].
   character(len=*),    intent(in)           :: string !< Text.
   character(len=*),    intent(in)           :: anchor !< Horizontal anchor.
   character(len=*),    intent(in), optional :: sup    !< Superscript appended to `string`.
   real(R8P),           intent(in), optional :: rotate !< Rotation [deg, clockwise].
   character(len=*),    intent(in), optional :: color  !< Text color.

   self%counts(12) = self%counts(12) + 1_I4P
   call self%backend_svg%text(x, y, string, anchor, sup, rotate, color)
   endsubroutine text

   subroutine begin_plot_area(self, x, y, width, height)
   !< Open the clipped plot area.
   class(counting_svg), intent(inout) :: self   !< Device.
   real(R8P),           intent(in)    :: x      !< Left side [px].
   real(R8P),           intent(in)    :: y      !< Top side [px].
   real(R8P),           intent(in)    :: width  !< Width [px].
   real(R8P),           intent(in)    :: height !< Height [px].

   self%counts(13) = self%counts(13) + 1_I4P
   call self%backend_svg%begin_plot_area(x, y, width, height)
   endsubroutine begin_plot_area

   subroutine end_plot_area(self)
   !< Close the plot area.
   class(counting_svg), intent(inout) :: self !< Device.

   self%counts(14) = self%counts(14) + 1_I4P
   call self%backend_svg%end_plot_area
   endsubroutine end_plot_area

   subroutine data_polyline(self, x, y, color, line_width, dasharray)
   !< Polyline [unit square].
   class(counting_svg), intent(inout) :: self       !< Device.
   real(R8P),           intent(in)    :: x(:)       !< Abscissae.
   real(R8P),           intent(in)    :: y(:)       !< Ordinates.
   character(len=*),    intent(in)    :: color      !< Stroke color.
   real(R8P),           intent(in)    :: line_width !< Stroke width [px].
   character(len=*),    intent(in)    :: dasharray  !< SVG dash array, empty for solid.

   self%counts(15) = self%counts(15) + 1_I4P
   call self%backend_svg%data_polyline(x, y, color, line_width, dasharray)
   endsubroutine data_polyline

   subroutine data_dots(self, x, y, color, diameter, pt, line_width)
   !< Dots or markers [unit square].
   class(counting_svg), intent(inout)        :: self       !< Device.
   real(R8P),           intent(in)           :: x(:)       !< Abscissae.
   real(R8P),           intent(in)           :: y(:)       !< Ordinates.
   character(len=*),    intent(in)           :: color      !< Fill color.
   real(R8P),           intent(in)           :: diameter   !< Dot diameter, or marker width [px].
   integer(I4P),        intent(in), optional :: pt         !< gnuplot point type.
   real(R8P),           intent(in), optional :: line_width !< Marker line width [px].

   self%counts(16) = self%counts(16) + 1_I4P
   call self%backend_svg%data_dots(x, y, color, diameter, pt, line_width)
   endsubroutine data_dots

   subroutine data_bars(self, x1, y1, x2, y2, color, line_width, cap, vertical)
   !< Error bars [unit square].
   class(counting_svg), intent(inout) :: self       !< Device.
   real(R8P),           intent(in)    :: x1(:)      !< Bar start abscissae.
   real(R8P),           intent(in)    :: y1(:)      !< Bar start ordinates.
   real(R8P),           intent(in)    :: x2(:)      !< Bar end abscissae.
   real(R8P),           intent(in)    :: y2(:)      !< Bar end ordinates.
   character(len=*),    intent(in)    :: color      !< Stroke color.
   real(R8P),           intent(in)    :: line_width !< Stroke width [px].
   real(R8P),           intent(in)    :: cap        !< Cap length [px].
   logical,             intent(in)    :: vertical   !< Vertical bars.

   self%counts(17) = self%counts(17) + 1_I4P
   call self%backend_svg%data_bars(x1, y1, x2, y2, color, line_width, cap, vertical)
   endsubroutine data_bars

   subroutine data_polygon(self, x, y, fill, opacity, stroke, line_width, ghost)
   !< Filled polygon [unit square].
   class(counting_svg), intent(inout)        :: self       !< Device.
   real(R8P),           intent(in)           :: x(:)       !< Vertex abscissae.
   real(R8P),           intent(in)           :: y(:)       !< Vertex ordinates.
   character(len=*),    intent(in)           :: fill       !< Fill color.
   real(R8P),           intent(in)           :: opacity    !< Fill opacity.
   character(len=*),    intent(in)           :: stroke     !< Border color.
   real(R8P),           intent(in)           :: line_width !< Border width [px].
   logical,             intent(in), optional :: ghost      !< Unlit cell of a segmented fill.

   self%counts(18) = self%counts(18) + 1_I4P
   call self%backend_svg%data_polygon(x, y, fill, opacity, stroke, line_width, ghost)
   endsubroutine data_polygon

   subroutine data_image(self, x0, y0, x1, y1, rgba)
   !< Raster image [unit square].
   class(counting_svg), intent(inout) :: self        !< Device.
   real(R8P),           intent(in)    :: x0          !< First corner abscissa.
   real(R8P),           intent(in)    :: y0          !< First corner ordinate.
   real(R8P),           intent(in)    :: x1          !< Opposite corner abscissa.
   real(R8P),           intent(in)    :: y1          !< Opposite corner ordinate.
   integer(I4P),        intent(in)    :: rgba(:,:,:) !< Pixels.

   self%counts(19) = self%counts(19) + 1_I4P
   call self%backend_svg%data_image(x0, y0, x1, y1, rgba)
   endsubroutine data_image

   subroutine readout(self, x, y, height, masks, label, prefix, suffix, color, font_size)
   !< Seven-segment readout [px].
   class(counting_svg), intent(inout) :: self      !< Device.
   real(R8P),           intent(in)    :: x         !< Left side [px].
   real(R8P),           intent(in)    :: y         !< Top side [px].
   real(R8P),           intent(in)    :: height    !< Digit height [px].
   integer(I4P),        intent(in)    :: masks(:)  !< Segments of each cell.
   character(len=*),    intent(in)    :: label     !< Label, empty for none.
   character(len=*),    intent(in)    :: prefix    !< Text before the glass.
   character(len=*),    intent(in)    :: suffix    !< Text after the glass.
   character(len=*),    intent(in)    :: color     !< Color of the lit segments.
   real(R8P),           intent(in)    :: font_size !< Font size of the texts [px].

   self%counts(20) = self%counts(20) + 1_I4P
   call self%backend_svg%readout(x, y, height, masks, label, prefix, suffix, color, font_size)
   endsubroutine readout

   subroutine data_arrows(self, x1, y1, x2, y2, color, line_width, head, filled)
   !< Arrows [unit square].
   class(counting_svg), intent(inout) :: self       !< Device.
   real(R8P),           intent(in)    :: x1(:)      !< Tail abscissae.
   real(R8P),           intent(in)    :: y1(:)      !< Tail ordinates.
   real(R8P),           intent(in)    :: x2(:)      !< Tip abscissae.
   real(R8P),           intent(in)    :: y2(:)      !< Tip ordinates.
   character(len=*),    intent(in)    :: color      !< Stroke color.
   real(R8P),           intent(in)    :: line_width !< Stroke width [px].
   integer(I4P),        intent(in)    :: head       !< Heads.
   logical,             intent(in)    :: filled     !< Filled heads.

   self%counts(21) = self%counts(21) + 1_I4P
   call self%backend_svg%data_arrows(x1, y1, x2, y2, color, line_width, head, filled)
   endsubroutine data_arrows

   subroutine data_label(self, x, y, string, anchor, rotate, color, dx, dy)
   !< Text at a point [unit square].
   class(counting_svg), intent(inout) :: self   !< Device.
   real(R8P),           intent(in)    :: x      !< Anchor abscissa [unit].
   real(R8P),           intent(in)    :: y      !< Anchor ordinate [unit].
   character(len=*),    intent(in)    :: string !< Text.
   character(len=*),    intent(in)    :: anchor !< Horizontal anchor.
   real(R8P),           intent(in)    :: rotate !< Rotation [deg, counterclockwise].
   character(len=*),    intent(in)    :: color  !< Text color.
   real(R8P),           intent(in)    :: dx     !< Horizontal offset [px].
   real(R8P),           intent(in)    :: dy     !< Vertical offset [px, downward].

   self%counts(22) = self%counts(22) + 1_I4P
   call self%backend_svg%data_label(x, y, string, anchor, rotate, color, dx, dy)
   endsubroutine data_label
endmodule foresight_device_test_svg

module foresight_device_test_min
!< Minimal concrete `backend_object` subclass implementing ONLY the 10 deferred core primitives.
use foresight_backend, only : backend_object
use penf, only : I4P, R8P

implicit none
private
public :: check_minimal_and_errors, minimal_backend

type, extends(backend_object) :: minimal_backend
   !< Minimal output device overriding only the 10 deferred primitives of `backend_object`.
   integer(I4P) :: pages = 0_I4P      !< begin_page/end_page balanced count.
   integer(I4P) :: areas = 0_I4P      !< begin_plot_area/end_plot_area balanced count.
   integer(I4P) :: polylines = 0_I4P  !< Page polyline calls (including rect/dots/polygon fallbacks).
   integer(I4P) :: texts = 0_I4P      !< Page text calls.
   integer(I4P) :: dlines = 0_I4P     !< data_polyline calls (including data_bars/data_arrows fallbacks).
   integer(I4P) :: ddots = 0_I4P      !< data_dots calls.
   integer(I4P) :: dpolys = 0_I4P     !< data_polygon calls.
   contains
      procedure, pass(self) :: begin_page      => min_begin_page
      procedure, pass(self) :: end_page        => min_end_page
      procedure, pass(self) :: polyline        => min_polyline
      procedure, pass(self) :: text            => min_text
      procedure, pass(self) :: text_width      => min_text_width
      procedure, pass(self) :: begin_plot_area => min_begin_plot_area
      procedure, pass(self) :: end_plot_area   => min_end_plot_area
      procedure, pass(self) :: data_polyline   => min_data_polyline
      procedure, pass(self) :: data_dots       => min_data_dots
      procedure, pass(self) :: data_polygon    => min_data_polygon
endtype minimal_backend

contains
   subroutine min_begin_page(self, file, width, height, font_size)
   class(minimal_backend), intent(inout) :: self
   character(len=*),       intent(in)    :: file
   real(R8P),              intent(in)    :: width
   real(R8P),              intent(in)    :: height
   real(R8P),              intent(in)    :: font_size
   self%pages = self%pages + 1_I4P
   endsubroutine min_begin_page

   subroutine min_end_page(self)
   class(minimal_backend), intent(inout) :: self
   self%pages = self%pages + 1_I4P
   endsubroutine min_end_page

   subroutine min_polyline(self, x, y, color, line_width, dasharray)
   class(minimal_backend), intent(inout) :: self
   real(R8P),              intent(in)    :: x(:)
   real(R8P),              intent(in)    :: y(:)
   character(len=*),       intent(in)    :: color
   real(R8P),              intent(in)    :: line_width
   character(len=*),       intent(in)    :: dasharray
   self%polylines = self%polylines + 1_I4P
   endsubroutine min_polyline

   subroutine min_text(self, x, y, string, anchor, sup, rotate, color)
   class(minimal_backend), intent(inout)        :: self
   real(R8P),              intent(in)           :: x
   real(R8P),              intent(in)           :: y
   character(len=*),       intent(in)           :: string
   character(len=*),       intent(in)           :: anchor
   character(len=*),       intent(in), optional :: sup
   real(R8P),              intent(in), optional :: rotate
   character(len=*),       intent(in), optional :: color
   self%texts = self%texts + 1_I4P
   endsubroutine min_text

   pure function min_text_width(self, string, sup, font_size) result(width)
   class(minimal_backend), intent(in) :: self
   character(len=*),       intent(in) :: string
   character(len=*),       intent(in) :: sup
   real(R8P),              intent(in) :: font_size
   real(R8P)                          :: width
   width = 0.6_R8P * font_size * real(len_trim(string) + len_trim(sup), R8P)
   endfunction min_text_width

   subroutine min_begin_plot_area(self, x, y, width, height)
   class(minimal_backend), intent(inout) :: self
   real(R8P),              intent(in)    :: x
   real(R8P),              intent(in)    :: y
   real(R8P),              intent(in)    :: width
   real(R8P),              intent(in)    :: height
   self%areas = self%areas + 1_I4P
   endsubroutine min_begin_plot_area

   subroutine min_end_plot_area(self)
   class(minimal_backend), intent(inout) :: self
   self%areas = self%areas + 1_I4P
   endsubroutine min_end_plot_area

   subroutine min_data_polyline(self, x, y, color, line_width, dasharray)
   class(minimal_backend), intent(inout) :: self
   real(R8P),              intent(in)    :: x(:)
   real(R8P),              intent(in)    :: y(:)
   character(len=*),       intent(in)    :: color
   real(R8P),              intent(in)    :: line_width
   character(len=*),       intent(in)    :: dasharray
   self%dlines = self%dlines + 1_I4P
   endsubroutine min_data_polyline

   subroutine min_data_dots(self, x, y, color, diameter, pt, line_width)
   class(minimal_backend), intent(inout)        :: self
   real(R8P),              intent(in)           :: x(:)
   real(R8P),              intent(in)           :: y(:)
   character(len=*),       intent(in)           :: color
   real(R8P),              intent(in)           :: diameter
   integer(I4P),           intent(in), optional :: pt
   real(R8P),              intent(in), optional :: line_width
   self%ddots = self%ddots + 1_I4P
   endsubroutine min_data_dots

   subroutine min_data_polygon(self, x, y, fill, opacity, stroke, line_width, ghost)
   class(minimal_backend), intent(inout)        :: self
   real(R8P),              intent(in)           :: x(:)
   real(R8P),              intent(in)           :: y(:)
   character(len=*),       intent(in)           :: fill
   real(R8P),              intent(in)           :: opacity
   character(len=*),       intent(in)           :: stroke
   real(R8P),              intent(in)           :: line_width
   logical,                intent(in), optional :: ghost
   self%dpolys = self%dpolys + 1_I4P
   endsubroutine min_data_polygon

   subroutine check_minimal_and_errors(passed)
   !< Verify minimal 10-primitive `backend_object` subclassing and solver-safe `set_abort_on_error(.false.)` mode.
   use foresight_figure, only : figure_object
   logical, intent(out)          :: passed !< All checks passed.
   type(figure_object)           :: fig    !< Figure.
   type(minimal_backend)         :: mdev   !< 10-primitive minimal backend.
   real(R8P)                     :: x(3), y(3), y2(2), yl(3), yh(3), dx(3), dy(3), g(2, 2)
   integer(I4P)                  :: ios    !< Draw status.
   character(len=:), allocatable :: msg    !< Draw message.
   character(len=:), allocatable :: err1   !< First sticky error.

   x = [1.0_R8P, 2.0_R8P, 3.0_R8P]
   y = [1.0_R8P, 4.0_R8P, 9.0_R8P]
   y2 = [1.0_R8P, 2.0_R8P]
   yl = y - 0.5_R8P
   yh = y + 0.5_R8P
   dx = 0.2_R8P
   dy = 0.3_R8P
   g = reshape([1.0_R8P, 2.0_R8P, 3.0_R8P, 4.0_R8P], [2, 2])

   ! 1. Minimal 10-primitive backend renders lines, points, bars, arrows, filled curves, images, readouts and labels
   call fig%set_title('minimal')
   call fig%plot(x, y, title='line', with='linespoints')
   call fig%plot(x, y, title='bars', with='yerrorbars', ylow=yl, yhigh=yh)
   call fig%plot(x, y, title='vec', with='vectors', dx=dx, dy=dy)
   call fig%plot(x, y, title='fill', with='filledcurves', base=0.0_R8P)
   call fig%plot(x, y, title='val', with='readout')
   call fig%image(g)
   call fig%draw(mdev, iostat=ios, iomsg=msg)
   passed = ios == 0_I4P .and. mdev%pages == 2_I4P .and. mdev%areas == 2_I4P .and. mdev%polylines > 0_I4P .and. &
            mdev%texts > 0_I4P .and. mdev%dlines > 0_I4P .and. mdev%ddots > 0_I4P .and. mdev%dpolys > 0_I4P

   ! 2. Solver-safe error handling: errors are recorded without aborting, first error is sticky until clear_error()
   call fig%init()
   call fig%set_abort_on_error(.false.)
   passed = passed .and. fig%ok() .and. len(fig%last_error()) == 0

   ! Mismatched array sizes inside axes%add_series
   call fig%plot(x, y2)
   err1 = fig%last_error()
   passed = passed .and. (.not. fig%ok()) .and. index(err1, 'different sizes') > 0

   ! Sticky: a second error does not overwrite the first until clear_error()
   call fig%set_theme('no_such_theme')
   passed = passed .and. (.not. fig%ok()) .and. fig%last_error() == err1

   ! clear_error resets status; next error (negative pt in axes%add_series) is captured
   call fig%clear_error()
   passed = passed .and. fig%ok() .and. len(fig%last_error()) == 0
   call fig%plot(x, y, pt=-1_I4P)
   passed = passed .and. (.not. fig%ok()) .and. index(fig%last_error(), 'point type') > 0

   ! Unsupported plotting style (guarded before style_with)
   call fig%clear_error()
   call fig%plot(x, y, with='no_such_style')
   passed = passed .and. (.not. fig%ok()) .and. index(fig%last_error(), 'unsupported plotting style') > 0

   ! Figure-level errors: palette, wall, multiplot, bad save extension without iostat=
   call fig%clear_error()
   call fig%set_palette('no_such_palette')
   passed = passed .and. (.not. fig%ok()) .and. index(fig%last_error(), 'palette') > 0

   call fig%clear_error()
   call fig%set_wall('bogus')
   passed = passed .and. (.not. fig%ok()) .and. index(fig%last_error(), 'set_wall') > 0

   call fig%clear_error()
   call fig%set_multiplot(rows=-1_I4P, cols=2_I4P)
   passed = passed .and. (.not. fig%ok()) .and. index(fig%last_error(), 'set_multiplot') > 0

   call fig%clear_error()
   call fig%save('bad_output.unknown_ext')
   passed = passed .and. (.not. fig%ok()) .and. index(fig%last_error(), 'unknown_ext') > 0

   ! Recovery after clear_error(): valid plot and draw succeed
   call fig%clear_error()
   call fig%plot(x, y, title='recovered')
   mdev%pages = 0_I4P
   mdev%areas = 0_I4P
   mdev%polylines = 0_I4P
   mdev%texts = 0_I4P
   mdev%dlines = 0_I4P
   mdev%ddots = 0_I4P
   mdev%dpolys = 0_I4P
   call fig%draw(mdev)
   passed = passed .and. fig%ok() .and. mdev%pages == 2_I4P .and. mdev%dlines > 0_I4P
   endsubroutine check_minimal_and_errors
endmodule foresight_device_test_min

!< foresight_device_test, a figure drawn on a device given by the caller (figure_object%draw).
program foresight_device_test
!< foresight_device_test, a figure drawn on a device given by the caller (figure_object%draw).
!<
!< The device here is the SVG device extended by a program, as a caller would extend `backend_object`: each of its
!< primitives counts its calls, then draws as the SVG device does. Each gallery script `cb_*.gp` is run, then its
!< figure is saved (`save`) and drawn on that device (`draw`): the two pages must be the same bytes (the caller's device
!< receives every call `save`'s device receives, in the same order, with the same arguments), and every primitive must
!< be called by some script. The scripts run as the gallery runs them (scripts/docs_examples.sh): in a directory holding
!< its input files (`docs/examples/files`) and its scripts (`docs/examples/src`), here `build/foresight_device_test`,
!< made by the test, which runs itself there and then removes it; the logs the gallery's pretend solver writes first
!< (`docs/examples/src/solver.f90`: `run.dat`, `run.csv`) are written by the test. A script that fails is listed and
!< counted.
! Import specific modules rather than the umbrella `foresight` module, and keep `check_minimal_and_errors`
! inside `foresight_device_test_min`: in nvfortran 26.9, loading both `foresight_figure` and `foresight_script`
! alongside extended-type structure constructors in the same scoping unit crashes `fort1` (`bad dtype` / SIGSEGV).
use foresight_script, only : script_object
use penf, only : I4P, R8P
use foresight_device_test_min, only : check_minimal_and_errors
use foresight_device_test_svg, only : counting_svg, NPRIMS, PRIMS

implicit none
character(len=*), parameter   :: RUN_DIR = 'build/foresight_device_test' !< The run directory.
character(len=*), parameter   :: LIST = 'foresight_device_test.list'      !< The gallery's scripts.
character(len=*), parameter   :: SAVED = 'foresight_device_test_save.svg' !< The page of `save`.
character(len=*), parameter   :: DRAWN = 'foresight_device_test_draw.svg' !< The page of `draw`.
type(script_object)           :: interpreter !< Runs a script.
type(counting_svg)            :: device      !< The caller's device.
character(len=512)            :: script      !< A script's file.
character(len=512)            :: argument    !< A command-line argument.
character(len=:), allocatable :: iomsg       !< Error message.
integer(I4P)                  :: iostat      !< Status.
integer(I4P)                  :: unit        !< List unit.
integer(I4P)                  :: total(NPRIMS) = 0_I4P !< Calls of each primitive, every script.
integer(I4P)                  :: checked     !< Scripts whose pages were compared.
integer(I4P)                  :: failed      !< Scripts that did not run.
integer(I4P)                  :: differ      !< Scripts whose two pages differ.
integer(I4P)                  :: k           !< Counter.
logical                       :: min_ok      !< Minimal backend & solver-safe error checks passed.

call get_command_argument(1, argument)
if (trim(argument) /= '--run') then
   ! the parent: the run directory made, the test run there, the directory removed
   call get_command_argument(0, argument)
   if (argument(1:1) /= '/') argument = '"$OLDPWD"/'//trim(argument)
   call execute_command_line('rm -rf '//RUN_DIR//' && mkdir -p '//RUN_DIR//' && cp -R docs/examples/files/. '// &
                             RUN_DIR//'/ && cp docs/examples/src/*.gp '//RUN_DIR//'/ && cd '//RUN_DIR//' && '// &
                             trim(argument)//' --run', exitstat=iostat)
   call execute_command_line('rm -rf '//RUN_DIR)
   if (iostat /= 0_I4P) error stop 1
   stop
endif

call solver_logs
call execute_command_line('ls cb_*.gp > '//LIST)
checked = 0_I4P
failed = 0_I4P
differ = 0_I4P
open(newunit=unit, file=LIST, status='old', action='read')
do
   read(unit, '(A)', iostat=iostat) script
   if (iostat /= 0_I4P) exit
   call interpreter%init(SAVED)
   call interpreter%run_file(trim(script), iostat, iomsg)
   if (iostat == 0_I4P) call interpreter%figure%save(SAVED, iostat=iostat, iomsg=iomsg)
   if (iostat /= 0_I4P) then
      failed = failed + 1_I4P
      print '(A)', 'foresight_device_test: not run: '//trim(script)//': '//iomsg
      cycle
   endif
   device%path = DRAWN
   device%counts = 0_I4P
   device%glyphs = interpreter%figure%svg_glyphs
   device%effort = interpreter%figure%deflate_effort
   call interpreter%figure%draw(device, iostat=iostat, iomsg=iomsg)
   checked = checked + 1_I4P
   if (iostat /= 0_I4P .or. .not. same_bytes(SAVED, DRAWN)) then
      differ = differ + 1_I4P
      print '(A)', 'foresight_device_test: draw differs from save: '//trim(script)
   endif
   total = total + device%counts
enddo
close(unit)

call check_minimal_and_errors(min_ok)
print '(A,I0,A,I0,A,I0)', 'scripts checked ', checked, ', not run ', failed, ', differing ', differ
do k = 1_I4P, NPRIMS
   print '(A,A,I0)', PRIMS(k), ' ', total(k)
enddo
print '(A,L1)', 'minimal backend and solver-safe errors: ', min_ok
print '(A,L1)', 'Are all tests passed? ', checked > 0_I4P .and. differ == 0_I4P .and. all(total > 0_I4P) .and. min_ok
if (checked == 0_I4P .or. differ > 0_I4P .or. any(total == 0_I4P) .or. .not. min_ok) error stop 1

contains
   subroutine solver_logs()
   !< The logs of the gallery's pretend flow solver (docs/examples/src/solver.f90), which its scripts read: `run.dat`
   !< (iteration, three residuals, drag coefficient and its error, a restart at iteration 60) and `run.csv`.
   integer(I4P) :: dat    !< run.dat unit.
   integer(I4P) :: csv    !< run.csv unit.
   integer(I4P) :: it     !< Iteration.
   real(R8P)    :: t      !< Iteration as a real.
   real(R8P)    :: rho    !< Continuity residual.
   real(R8P)    :: mom    !< Momentum residual.
   real(R8P)    :: energy !< Energy residual.
   real(R8P)    :: cd     !< Drag coefficient.
   real(R8P)    :: dcd    !< Its error.

   open(newunit=dat, file='run.dat', status='replace', action='write')
   open(newunit=csv, file='run.csv', status='replace', action='write')
   write(dat, '(A)') '# iteration  continuity  momentum  energy  cd  dcd'
   write(csv, '(A)') 'iteration,continuity,momentum,energy,cd,dcd'
   do it = 1_I4P, 120_I4P
      t = real(it, R8P)
      rho = 10.0_R8P**(-0.045_R8P * t) * (1.0_R8P + 0.35_R8P * sin(t / 3.0_R8P))
      mom = 10.0_R8P**(-0.040_R8P * t - 0.4_R8P) * (1.0_R8P + 0.25_R8P * cos(t / 4.0_R8P))
      energy = 10.0_R8P**(-0.050_R8P * t + 0.3_R8P)
      cd = 0.30_R8P + 0.25_R8P * exp(-t / 25.0_R8P) * cos(t / 6.0_R8P)
      dcd = 0.04_R8P / sqrt(t)
      if (it == 61_I4P) write(dat, '(A)') ''
      write(dat, '(I0,5(1X,ES12.5E2))') it, rho, mom, energy, cd, dcd
      write(csv, '(I0,5(",",ES12.5E2))') it, rho, mom, energy, cd, dcd
   enddo
   close(dat)
   close(csv)
   endsubroutine solver_logs

   function same_bytes(file_a, file_b) result(same)
   !< Whether two files hold the same bytes.
   character(len=*), intent(in)  :: file_a !< A file.
   character(len=*), intent(in)  :: file_b !< Another.
   logical                       :: same   !< The same bytes.
   character(len=:), allocatable :: a      !< First file's bytes.
   character(len=:), allocatable :: b      !< Second file's bytes.

   a = bytes(file_a)
   b = bytes(file_b)
   same = len(a) == len(b)
   if (same) same = a == b
   endfunction same_bytes

   function bytes(file) result(content)
   !< A file's bytes (empty if it cannot be read).
   character(len=*), intent(in)  :: file    !< File.
   character(len=:), allocatable :: content !< Its bytes.
   integer(I4P)                  :: unit    !< Unit.
   integer(I4P)                  :: size    !< Size [bytes].
   integer(I4P)                  :: iostat  !< Status.

   inquire(file=file, size=size)
   if (size <= 0_I4P) then
      content = ''
      return
   endif
   allocate(character(len=size) :: content)
   open(newunit=unit, file=file, access='stream', form='unformatted', action='read', iostat=iostat)
   if (iostat /= 0_I4P) then
      content = ''
      return
   endif
   read(unit, iostat=iostat) content
   close(unit)
   endfunction bytes
endprogram foresight_device_test
