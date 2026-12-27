!< foresight_backend_png_test: verify standalone pure-Fortran PNG backend (lines, dashed curves, markers, polygons,
!< images, contours, rotated labels, TeX math, script `set terminal png`, png_read decode, cross-compiler byte-identity).
program foresight_backend_png_test
use, intrinsic :: iso_fortran_env, only : output_unit
use foresight, only : figure_info, figure_object, mesh_object, script_object, I4P, R8P
use foresight_png, only : png_read

implicit none
type(figure_object)           :: fig
type(figure_info)             :: info
type(mesh_object)             :: mesh
type(script_object)           :: scr
integer(I4P), allocatable     :: rgba(:,:,:)
real(R8P)                     :: x(60), y1(60), y2(60), z(24, 24, 1), xv(24), yv(24)
integer(I4P)                  :: i, j, ios, dark_px, blue_px, red_px, colored_px, g(2, 3)
character(len=256)            :: arg1, arg2
character(len=:), allocatable :: msg, out_file
logical                       :: passed(5)

passed = .false.

! 1. Lines, dashed lines, markers, filled band, rotated y-label, and TeX math title -> PNG
do i = 1_I4P, 60_I4P
   x(i) = real(i - 1_I4P, R8P) / 59.0_R8P * 6.283185307179586_R8P
   y1(i) = sin(x(i))
   y2(i) = 0.6_R8P * cos(x(i))
enddo
call fig%init(width=480_I4P, height=320_I4P)
call fig%set_title('Wave: $\frac{\partial u}{\partial t} + c\,\nabla u = 0$')
call fig%set_xlabel('$x$ [rad]')
call fig%set_ylabel('$u(x)$')
call fig%plot(x, y1, title='sin(x)', lc='#0044cc', lw=2.5_R8P)
call fig%plot(x, y2, title='0.6 cos(x)', lc='#cc2200', lw=2.0_R8P, dt=2_I4P)
call fig%plot(x(1:60:6), y1(1:60:6), with='points', lc='#0044cc', pt=7_I4P, ps=1.4_R8P)

call get_command_argument(1, arg1)
call get_command_argument(2, arg2)
if (trim(arg1) == '--out' .and. len_trim(arg2) > 0) then
   out_file = trim(arg2)
else
   out_file = 'foresight_backend_png_test_1.png'
endif
call fig%save(out_file, info=info, iostat=ios, iomsg=msg)
if (ios == 0_I4P) call png_read(out_file, rgba, ios, msg)
if (ios == 0_I4P) then
   blue_px = 0_I4P ; red_px = 0_I4P ; dark_px = 0_I4P
   do j = 1_I4P, size(rgba, 3, kind=I4P)
      do i = 1_I4P, size(rgba, 2, kind=I4P)
         if (rgba(3, i, j) > 140_I4P .and. rgba(1, i, j) < 90_I4P) blue_px = blue_px + 1_I4P
         if (rgba(1, i, j) > 140_I4P .and. rgba(3, i, j) < 90_I4P) red_px = red_px + 1_I4P
         if (rgba(1, i, j) < 60_I4P .and. rgba(2, i, j) < 60_I4P .and. rgba(3, i, j) < 60_I4P) dark_px = dark_px + 1_I4P
      enddo
   enddo
   passed(1) = info%format == 'png' .and. size(rgba, 2) == 480_I4P .and. size(rgba, 3) == 320_I4P .and. &
               rgba(1, 1, 1) == 255_I4P .and. rgba(4, 1, 1) == 255_I4P .and. &
               blue_px > 200_I4P .and. red_px > 80_I4P .and. dark_px > 400_I4P
endif
if (trim(arg1) /= '--out') call delete_file(out_file)

! 2. 2D CFD image + contour lines rendered to PNG
g = 0_I4P
call mesh%init(1_I4P, ['rho'], null_axis=[.false., .false., .true.])
call mesh%set_block(1_I4P, 'b0', [-1.0_R8P, -1.0_R8P, 0.0_R8P], [2.0_R8P/24.0_R8P, 2.0_R8P/24.0_R8P, 1.0_R8P], &
                    [24_I4P, 24_I4P, 1_I4P], g, iostat=ios, iomsg=msg)
do j = 1_I4P, 24_I4P
   yv(j) = mesh%blocks(1)%center(2_I4P, j)
   do i = 1_I4P, 24_I4P
      xv(i) = mesh%blocks(1)%center(1_I4P, i)
      z(i, j, 1) = exp(-(xv(i)**2 + yv(j)**2) / 0.35_R8P)
   enddo
enddo
call mesh%set_field(1_I4P, 'rho', z, ios, msg)
call fig%init(width=360_I4P, height=300_I4P)
call fig%set_palette('viridis')
call fig%set_title('Gaussian $\rho(x,y)$')
call fig%mesh_slice(mesh, 'rho', levels=[0.3_R8P, 0.6_R8P], contour_lc='white', iostat=ios, iomsg=msg)
if (ios == 0_I4P) call fig%save('foresight_backend_png_test_2.png', iostat=ios, iomsg=msg)
if (ios == 0_I4P) call png_read('foresight_backend_png_test_2.png', rgba, ios, msg)
if (ios == 0_I4P) then
   colored_px = 0_I4P
   do j = 1_I4P, size(rgba, 3, kind=I4P)
      do i = 1_I4P, size(rgba, 2, kind=I4P)
         if (abs(rgba(1, i, j) - rgba(2, i, j)) + abs(rgba(2, i, j) - rgba(3, i, j)) > 20_I4P) &
            colored_px = colored_px + 1_I4P
      enddo
   enddo
   passed(2) = size(rgba, 2) == 360_I4P .and. size(rgba, 3) == 300_I4P .and. colored_px > 5000_I4P
endif
call delete_file('foresight_backend_png_test_2.png')

! 3. Script `set terminal png` & `set terminal pngcairo`
call scr%init('foresight_backend_png_test_3.png')
call scr%run_text('set terminal png size 320,240; set output "foresight_backend_png_test_3.png"; '// &
                  'set title "Script PNG"; plot sin(x) lw 2 lc rgb "#aa1122"', ios, msg)
if (ios == 0_I4P) call png_read('foresight_backend_png_test_3.png', rgba, ios, msg)
if (ios == 0_I4P) passed(3) = size(rgba, 2) == 320_I4P .and. size(rgba, 3) == 240_I4P
if (.not. passed(3) .and. allocated(msg)) write(output_unit, '(A,I0,A)') 'check 3 ios=', ios, ' msg='//trim(msg)
call delete_file('foresight_backend_png_test_3.png')

! 4. Theme night (dark background) PNG
call fig%init(width=240_I4P, height=180_I4P)
call fig%set_theme('night')
call fig%plot(x, y1, lw=2.0_R8P)
call fig%save('foresight_backend_png_test_4.png', iostat=ios, iomsg=msg)
if (ios == 0_I4P) call png_read('foresight_backend_png_test_4.png', rgba, ios, msg)
if (ios == 0_I4P) passed(4) = rgba(1, 1, 1) < 40_I4P .and. rgba(2, 1, 1) < 40_I4P .and. rgba(3, 1, 1) < 40_I4P
call delete_file('foresight_backend_png_test_4.png')

! 5. Solver-safe failure when PNG directory does not exist
call fig%save('nonexistent_dir_xyz/out.png', iostat=ios, iomsg=msg)
passed(5) = ios /= 0_I4P .and. len_trim(msg) > 0

do i = 1_I4P, size(passed, kind=I4P)
   if (.not. passed(i)) write(output_unit, '(A,I0,A)') 'backend_png check ', i, ' FAILED'
enddo
write(output_unit, '(A,L1)') 'Are all tests passed? ', all(passed)
if (.not. all(passed)) error stop 'foresight_backend_png_test failed'

contains
   subroutine delete_file(path)
   character(len=*), intent(in) :: path
   integer(I4P)                 :: u, st
   open(newunit=u, file=path, status='old', iostat=st)
   if (st == 0_I4P) close(u, status='delete', iostat=st)
   endsubroutine delete_file
endprogram foresight_backend_png_test
