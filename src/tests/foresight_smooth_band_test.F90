!< foresight_smooth_band_test, a band x:y1:y2 of filledcurves smoothed by a curve filter.
program foresight_smooth_band_test
!< foresight_smooth_band_test, a band x:y1:y2 of filledcurves smoothed by a curve filter.
!<
!< Both curves of the band are smoothed on the same `set samples` points (as gnuplot), followed by a second item, the
!< raw band (the gallery's cb_smooth_band.gp): the plot and the save run through, and the page is written. nvfortran
!< 26.9 lost the smoothed size of the first curve once the command has two items (the plot stopped with "ylow and y
!< have different sizes", szaghi/foresight#3).
use foresight, only : I4P, script_object

implicit none
character(len=*), parameter   :: OUTPUT = 'foresight_smooth_band_test.svg' !< The page.
character(len=*), parameter   :: NL = new_line('a')                         !< New line.
type(script_object)           :: interpreter    !< Runs the script.
character(len=:), allocatable :: iomsg          !< Error message.
integer(I4P)                  :: iostat         !< Status.
logical                       :: test_passed(2) !< List of passed tests.
integer(I4P)                  :: unit           !< Unit of the page.
integer(I4P)                  :: size           !< Its size [bytes].

test_passed = .false.
call interpreter%init(OUTPUT)
call interpreter%run_text('$ENVELOPE << EOD'//NL//'0 0.2 1.0'//NL//'1 0.6 1.6'//NL//'2 0.5 1.9'//NL//'3 1.1 2.2'//NL// &
                          '4 0.9 2.6'//NL//'5 1.5 2.4'//NL//'EOD'//NL//'set samples 100'//NL// &
                          'set key top left'//NL// &
                          'plot $ENVELOPE using 1:2:3 "%lf %lf %lf" smooth csplines with filledcurves fs transparent '// &
                          'solid 0.4 t "smoothed band", $ENVELOPE using 1:2:3 with filledcurves fs transparent solid 0.2 '// &
                          't "raw band"', iostat, iomsg)
test_passed(1) = iostat == 0_I4P
if (.not. test_passed(1)) print '(A)', 'run: '//iomsg
inquire(file=OUTPUT, size=size)
test_passed(2) = size > 0_I4P
open(newunit=unit, file=OUTPUT)
close(unit, status='delete')

print '(A,*(L1))', 'Tests: ', test_passed
print '(A,L1)', 'Are all tests passed? ', all(test_passed)
if (.not. all(test_passed)) error stop 1
endprogram foresight_smooth_band_test
