!< foresight_png test: the PNG reader against reference images (src/tests/png, written by scripts/png_refs.py).
program foresight_png_test
!< foresight_png test: the PNG reader against reference images (src/tests/png, written by scripts/png_refs.py).
!<
!< Each image of src/tests/png/list.txt (every color type and bit depth, Adam7 interlaced and not, every filter, stored,
!< fixed and dynamic Huffman blocks, two IDAT chunks) must decode to its NAME.rgba pixels byte for byte (gnuplot's
!< libgd rules); the damaged files (a bad CRC, a cut file, a bad signature) must be refused with an error, not read.
use, intrinsic :: iso_fortran_env, only : error_unit, output_unit
use penf, only : I1P, I4P
use foresight_png, only : base64_encode, png_read

implicit none
character(len=*), parameter   :: DIR = 'src/tests/png/' !< Reference images.
integer(I4P), allocatable     :: rgba(:,:,:) !< Pixels read.
integer(I1P), allocatable     :: expected(:) !< Pixels expected.
character(len=:), allocatable :: iomsg       !< Error message.
character(len=64)             :: name        !< Image name.
integer(I4P)                  :: iostat      !< Status.
integer(I4P)                  :: u           !< List unit.
integer(I4P)                  :: v           !< Image unit.
integer(I4P)                  :: nbytes      !< Bytes expected.
integer(I4P)                  :: images      !< Images read.
integer(I4P)                  :: bad         !< Failures.
integer(I4P)                  :: k           !< Counter.
logical                       :: test_passed(3) !< List of passed tests.

images = 0_I4P
bad = 0_I4P
open(newunit=u, file=DIR//'list.txt', action='read', status='old', iostat=iostat)
if (iostat /= 0_I4P) error stop 'foresight_png_test: cannot open src/tests/png/list.txt'
do
   read(u, '(A)', iostat=iostat) name
   if (iostat /= 0_I4P) exit
   if (len_trim(name) == 0) cycle
   images = images + 1_I4P
   call png_read(DIR//trim(name)//'.png', rgba, iostat, iomsg)
   if (iostat /= 0_I4P) then
      write(error_unit, '(A)') trim(name)//': '//iomsg
      bad = bad + 1_I4P
      cycle
   endif
   open(newunit=v, file=DIR//trim(name)//'.rgba', access='stream', form='unformatted', action='read', status='old')
   inquire(unit=v, size=nbytes)
   allocate(expected(nbytes))
   read(v) expected
   close(v)
   if (size(rgba) /= nbytes) then
      write(error_unit, '(A)') trim(name)//': wrong size'
      bad = bad + 1_I4P
   elseif (any(reshape(rgba, [size(rgba)]) /= iand(int(expected, I4P), 255_I4P))) then
      write(error_unit, '(A)') trim(name)//': pixels differ'
      bad = bad + 1_I4P
   endif
   deallocate(expected)
enddo
close(u)
test_passed(1) = bad == 0_I4P .and. images == 40_I4P
write(output_unit, '(A,I0,A,I0,A)') 'reference images: ', images, ', ', bad, ' wrong'
! damaged files: an error naming the file, no pixels
test_passed(2) = .true.
do k = 1_I4P, 3_I4P
   select case (k)
   case (1_I4P)
      name = 'bad_crc'
   case (2_I4P)
      name = 'bad_cut'
   case default
      name = 'bad_signature'
   endselect
   call png_read(DIR//trim(name)//'.png', rgba, iostat, iomsg)
   write(output_unit, '(A)') trim(name)//': '//iomsg
   test_passed(2) = test_passed(2) .and. iostat /= 0_I4P .and. index(iomsg, trim(name)//'.png') > 0
enddo
call png_read(DIR//'none.png', rgba, iostat, iomsg)
test_passed(2) = test_passed(2) .and. iostat /= 0_I4P
! stateless RFC 4648 base64 encoder (empty, 1/2/3-byte remainders, and signed high-bit bytes)
test_passed(3) = base64_encode([integer(I1P) ::]) == '' .and. &
                 base64_encode([int(iachar('f'), I1P)]) == 'Zg==' .and. &
                 base64_encode([int(iachar('f'), I1P), int(iachar('o'), I1P)]) == 'Zm8=' .and. &
                 base64_encode([int(iachar('f'), I1P), int(iachar('o'), I1P), int(iachar('o'), I1P)]) == 'Zm9v' .and. &
                 base64_encode([int(iachar('f'), I1P), int(iachar('o'), I1P), int(iachar('o'), I1P), &
                                int(iachar('b'), I1P)]) == 'Zm9vYg==' .and. &
                 base64_encode([int(iachar('f'), I1P), int(iachar('o'), I1P), int(iachar('o'), I1P), &
                                int(iachar('b'), I1P), int(iachar('a'), I1P)]) == 'Zm9vYmE=' .and. &
                 base64_encode([int(iachar('f'), I1P), int(iachar('o'), I1P), int(iachar('o'), I1P), &
                                int(iachar('b'), I1P), int(iachar('a'), I1P), int(iachar('r'), I1P)]) == 'Zm9vYmFy' .and. &
                 base64_encode([0_I1P, 127_I1P, int(-128, I1P), -1_I1P]) == 'AH+A/w=='
write(output_unit, '(A,3L2)') 'foresight_png checks:', test_passed
write(output_unit, '(A,L1)') 'Are all tests passed? ', all(test_passed)
if (.not. all(test_passed)) error stop 1
endprogram foresight_png_test
