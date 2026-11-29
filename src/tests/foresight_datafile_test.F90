!< foresight_datafile test: gnuplot data file layout (comments, missing cells, blocks, datasets), column extraction and
!< separated cells (CSV), the expected values probed on gnuplot 6.0.
program foresight_datafile_test
!< foresight_datafile test: gnuplot data file layout (comments, missing cells, blocks, datasets), column extraction and
!< separated cells (CSV), the expected values probed on gnuplot 6.0.
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite, ieee_is_nan, ieee_positive_inf, ieee_quiet_nan, ieee_value
use, intrinsic :: iso_fortran_env, only : output_unit
use foresight_datafile, only : datafile_object
use penf, only : I4P, R8P

implicit none
character(len=*), parameter   :: file = 'foresight_datafile_test.dat' !< Test data file.
type(datafile_object)         :: data                                 !< Data.
real(R8P), allocatable        :: x(:)                                 !< Abscissae.
real(R8P), allocatable        :: y(:)                                 !< Ordinates.
character(len=:), allocatable :: iomsg                                !< Error message.
integer(I4P)                  :: iostat                               !< Status.
integer(I4P)                  :: ux                                   !< Default abscissa column.
integer(I4P)                  :: uy                                   !< Default ordinate column.
integer(I4P)                  :: unit                                 !< File unit.
character(len=8), parameter   :: cells(25) = [character(len=8) :: '3abc', '1e', '1e5x', '-', '+.', '.5.5', '1.2.3', &
                                              '0x10', '1d3', 'inf', 'nan', '-inf', '1.5e+', '.e1', '2e-1q', '1E2', &
                                              '-.5', 'e3', '1.e2', '1e999', '0x1.8p1', '-0X10', '1e-999', '0x', '0xg']
                                                                      !< Cells probed on gnuplot 6.0.
real(R8P)                     :: expected(25)                         !< Their values, NaN for gaps.
logical                       :: test_passed(16)                      !< Per-check outcome.
integer(I4P)                  :: k                                    !< Counter.

! dataset 0: blocks {0,1,2} and {3,4}; dataset 1: {0,1}; a comment line and a missing cell
open(newunit=unit, file=file, action='write', status='replace')
write(unit, '(A)') '# t  a  b'
write(unit, '(A)') '0 1 10'
write(unit, '(A)') '# comment inside a block'
write(unit, '(A)') '1 2 ?'
write(unit, '(A)') '2 3 30   # trailing comment'
write(unit, '(A)') ''
write(unit, '(A)') '3 4 40'
write(unit, '(A)') '4 5 50'
write(unit, '(A)') ''
write(unit, '(A)') ''
write(unit, '(A)') '0 7 70'
write(unit, '(A)') '1 8'
close(unit)

call data%load(file, iostat, iomsg)
test_passed(1) = iostat == 0_I4P .and. data%nrows == 7_I4P

call data%default_using(ux, uy)
test_passed(2) = ux == 1_I4P .and. uy == 2_I4P

! all datasets: NaN breaks between blocks and datasets
call data%columns(1_I4P, 2_I4P, -1_I4P, 1_I4P, x, y)
test_passed(3) = size(x) == 9 .and. ieee_is_nan(x(4)) .and. ieee_is_nan(y(7)) .and. y(9) == 8.0_R8P

! a cell with no number and a short row are skipped, the line not broken (gnuplot): NaN only between blocks
call data%columns(1_I4P, 3_I4P, -1_I4P, 1_I4P, x, y)
test_passed(4) = size(y) == 7 .and. y(1) == 10.0_R8P .and. y(2) == 30.0_R8P .and. ieee_is_nan(y(3)) .and. &
                 y(5) == 50.0_R8P .and. ieee_is_nan(y(6)) .and. y(7) == 70.0_R8P

! index selects a dataset; pseudo-column 0 counts points within it
call data%columns(0_I4P, 2_I4P, 1_I4P, 1_I4P, x, y)
test_passed(5) = size(x) == 2 .and. x(1) == 0.0_R8P .and. x(2) == 1.0_R8P .and. y(1) == 7.0_R8P

! pseudo-column 0 runs across blocks of the same dataset
call data%columns(0_I4P, 2_I4P, 0_I4P, 1_I4P, x, y)
test_passed(6) = size(x) == 6 .and. x(5) == 3.0_R8P

! every 2 strides within each block
call data%columns(1_I4P, 2_I4P, -1_I4P, 2_I4P, x, y)
test_passed(7) = size(x) == 6 .and. y(1) == 1.0_R8P .and. y(2) == 3.0_R8P .and. y(4) == 4.0_R8P .and. y(6) == 7.0_R8P

! missing file is reported, not fatal
call data%load('foresight_no_such_file.dat', iostat, iomsg)
test_passed(8) = iostat /= 0_I4P .and. index(iomsg, 'cannot open') > 0

! single-column data defaults to 0:1
open(newunit=unit, file=file, action='write', status='replace')
write(unit, '(A)') '5'
write(unit, '(A)') '6'
close(unit)
call data%load(file, iostat, iomsg)
call data%default_using(ux, uy)
test_passed(9) = ux == 0_I4P .and. uy == 1_I4P

! CSV: a header row of non-numbers, blanks around cells, empty cells (also a trailing one), quoted numbers, a block
open(newunit=unit, file=file, action='write', status='replace')
write(unit, '(A)') 'time,res,coef'
write(unit, '(A)') '1,2,3'
write(unit, '(A)') '2, 4 ,'
write(unit, '(A)') '3,,9'
write(unit, '(A)') '"4","5e1",abc'
write(unit, '(A)') ''
write(unit, '(A)') '5'//achar(9)//',6,7  # comment'
close(unit)
call data%load(file, iostat, iomsg, separator=',')
test_passed(10) = iostat == 0_I4P .and. data%nrows == 6_I4P .and. data%first(3) - data%first(2) == 3_I4P .and. &
                  data%first(4) - data%first(3) == 3_I4P
! the header row, empty cells and abc hold no number: those points are skipped (gnuplot), NaN only between blocks
call data%columns(1_I4P, 3_I4P, -1_I4P, 1_I4P, x, y)
test_passed(11) = size(x) == 4 .and. x(1) == 1.0_R8P .and. y(1) == 3.0_R8P .and. x(2) == 3.0_R8P .and. &
                  y(2) == 9.0_R8P .and. ieee_is_nan(x(3)) .and. x(4) == 5.0_R8P .and. y(4) == 7.0_R8P
call data%columns(1_I4P, 2_I4P, -1_I4P, 1_I4P, x, y)
test_passed(12) = size(y) == 5 .and. y(2) == 4.0_R8P .and. y(3) == 50.0_R8P .and. ieee_is_nan(y(4)) .and. &
                  y(5) == 6.0_R8P

! tab separated: two tabs leave an empty cell
open(newunit=unit, file=file, action='write', status='replace')
write(unit, '(A)') '1'//achar(9)//achar(9)//'3'
write(unit, '(A)') '2'//achar(9)//'4'//achar(9)//'5'
close(unit)
call data%load(file, iostat, iomsg, separator=achar(9))
call data%columns(1_I4P, 2_I4P, -1_I4P, 1_I4P, x, y)
test_passed(13) = iostat == 0_I4P .and. size(y) == 1 .and. y(1) == 4.0_R8P

! whitespace separated: a double quoted cell holds blanks and is not a number
open(newunit=unit, file=file, action='write', status='replace')
write(unit, '(A)') '"a b" 1 2'
close(unit)
call data%load(file, iostat, iomsg)
test_passed(14) = iostat == 0_I4P .and. data%nvalues == 3_I4P .and. ieee_is_nan(data%values(1)) .and. &
                  data%values(3) == 2.0_R8P

! a cell is its longest leading number, as C strtod (gnuplot 6.0): hexadecimal included, out of range a gap, and
! `1e999` raising no IEEE overflow in the debug build
expected = [3.0_R8P, 1.0_R8P, 1.0e5_R8P, nan(), nan(), 0.5_R8P, 1.2_R8P, 16.0_R8P, 1.0_R8P, inf(1.0_R8P), nan(), &
            inf(-1.0_R8P), &
            1.5_R8P, nan(), 0.2_R8P, 100.0_R8P, -0.5_R8P, nan(), 100.0_R8P, nan(), 3.0_R8P, -16.0_R8P, 0.0_R8P, &
            0.0_R8P, 0.0_R8P]
open(newunit=unit, file=file, action='write', status='replace')
do k = 1, size(cells)
   write(unit, '(I0,1X,A)') k, trim(cells(k))
enddo
close(unit)
call data%load(file, iostat, iomsg)
! the cell values as read (the second cell of each row)
y = [(data%values(data%first(k) + 1), k = 1, size(cells))]
test_passed(15) = iostat == 0_I4P .and. data%nrows == size(cells)
if (test_passed(15)) then
   do k = 1, size(cells)
      if (ieee_is_nan(expected(k)) .neqv. ieee_is_nan(y(k))) then
         test_passed(15) = .false.
      elseif (.not. ieee_is_nan(expected(k))) then
         if (y(k) /= expected(k)) test_passed(15) = .false.
      endif
      if (.not. test_passed(15)) then
         write(output_unit, '(A)') 'cell "'//trim(cells(k))//'" misread'
         exit
      endif
   enddo
endif
! plotted: the cells with no number (-, +., .e1, e3) skipped, inf, nan, -inf and 1e999 gaps (not finite), as gnuplot
call data%columns(1_I4P, 2_I4P, -1_I4P, 1_I4P, x, y)
test_passed(16) = size(y) == size(cells) - 4 .and. count(.not. ieee_is_finite(y)) == 4
open(newunit=unit, file=file)
close(unit, status='delete')

write(output_unit, '(A,16L2)') 'foresight_datafile checks:', test_passed
write(output_unit, '(A,L1)') 'Are all tests passed? ', all(test_passed)
if (.not. all(test_passed)) error stop 1

contains
   function inf(sgn) result(v)
   !< An infinity of the sign of `sgn` (strtod's `inf`, `-inf`).
   real(R8P), intent(in) :: sgn !< Sign.
   real(R8P)             :: v   !< Infinity.

   v = sign(ieee_value(1.0_R8P, ieee_positive_inf), sgn)
   endfunction inf

   function nan() result(v)
   !< Quiet NaN: a gap.
   real(R8P) :: v !< NaN.

   v = ieee_value(1.0_R8P, ieee_quiet_nan)
   endfunction nan
endprogram foresight_datafile_test
