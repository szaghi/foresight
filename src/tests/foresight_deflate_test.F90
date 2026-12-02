!< foresight deflate test: every zlib stream foresight writes inflates to its data, at the sizes promised.
program foresight_deflate_test
!< foresight deflate test: every zlib stream foresight writes inflates to its data, at the sizes promised.
!<
!< Seven inputs (empty, one byte, 1 MiB of zeros, 300000 pseudo-random bytes, 10000 lines of SVG path data, a 400x400
!< RGB image, the same as PNG rows of RGBA), each at both efforts, inflated by foresight_png's decoder (RFC 1951, the
!< Adler-32 checked) and compared byte for byte; then sizes: random data grows by at most 5 bytes a 32 KiB block and 6
!< for the zlib wrapper, the path data and the images shrink to the fractions measured when the module was written.
use, intrinsic :: iso_fortran_env, only : error_unit, output_unit
use foresight_deflate, only : deflate, DEFLATE_BEST, DEFLATE_FAST
use foresight_png, only : inflate
use penf, only : I1P, I4P, I8P, R8P

implicit none
integer(I1P), allocatable :: data(:)        !< Input.
integer(I4P)              :: sizes(7, 2)    !< Compressed sizes: input, effort.
integer(I4P)              :: lengths(7)     !< Input sizes.
character(len=6)          :: names(7) = ['empty ', 'one   ', 'zeros ', 'random', 'path  ', 'rgb   ', 'rgba  '] !< Inputs.
logical                   :: test_passed(5) !< Per-check outcome.
integer(I4P)              :: k              !< Input.
integer(I4P)              :: e              !< Effort.
integer(I8P)              :: t0             !< Clock.
integer(I8P)              :: t1             !< Clock.
integer(I8P)              :: rate           !< Clock rate.
real(R8P)                 :: seconds(2)     !< Time of the image and path data, fast effort.
integer(I4P)              :: timed          !< Bytes timed.

test_passed = .false.
test_passed(1) = .true.
seconds = 0.0_R8P
timed = 0_I4P
do k = 1, 7
   call make_input(k, data)
   lengths(k) = size(data, kind=I4P)
   do e = 1, 2
      call system_clock(t0, rate)
      if (.not. round_trip(data, merge(DEFLATE_FAST, DEFLATE_BEST, e == 1), sizes(k, e), seconds(e))) then
         test_passed(1) = .false.
         write(error_unit, '(A)') 'round trip failed: '//trim(names(k))//merge(' fast', ' best', e == 1)
      endif
   enddo
   write(output_unit, '(A8,I9,A,I8,A,I8)') trim(names(k)), lengths(k), ' bytes: fast ', sizes(k, 1), ', best ', sizes(k, 2)
   if (k >= 5) timed = timed + lengths(k)
enddo
write(output_unit, '(A,F7.2,A,F7.2,A)') 'deflate speed on path data and images: fast ', &
   1000.0_R8P * seconds(1) / (timed / 1048576.0_R8P), ' ms/MiB, best ', 1000.0_R8P * seconds(2) / (timed / 1048576.0_R8P), &
   ' ms/MiB'
! 2: incompressible data stored, not grown
test_passed(2) = all(sizes(4, :) <= lengths(4) + 5 * ((lengths(4) + 32767) / 32768) + 6)
! 3-4: path data and images at the fractions measured (fast, best)
test_passed(3) = ratio(5, 1) <= 0.35_R8P .and. ratio(6, 1) <= 0.30_R8P .and. ratio(7, 1) <= 0.30_R8P
test_passed(4) = ratio(5, 2) <= 0.25_R8P .and. ratio(6, 2) <= 0.18_R8P .and. ratio(7, 2) <= 0.15_R8P
! 5: zeros: the best effort finds the long matches
test_passed(5) = sizes(3, 2) < sizes(3, 1) .and. sizes(3, 2) <= 2000
if (all(test_passed)) then
   write(output_unit, '(A)') 'All tests passed'
else
   do k = 1, size(test_passed)
      if (.not. test_passed(k)) write(error_unit, '(A,I0,A)') 'check ', k, ' failed'
   enddo
   error stop 'foresight_deflate_test: FAILED'
endif
contains
   function ratio(k, e) result(r)
   !< Compressed size over input size.
   integer(I4P), intent(in) :: k !< Input.
   integer(I4P), intent(in) :: e !< Effort.
   real(R8P)                :: r !< Ratio.

   r = real(sizes(k, e), R8P) / real(max(1_I4P, lengths(k)), R8P)
   endfunction ratio

   function round_trip(data, effort, packed, elapsed) result(ok)
   !< Whether `data` compressed at `effort` inflates back to itself; `packed` the compressed size, the compression's
   !< time added to `elapsed` for the path data and the images.
   integer(I1P), intent(in)      :: data(:) !< Data.
   integer(I4P), intent(in)      :: effort  !< Effort.
   integer(I4P), intent(out)     :: packed  !< Compressed size.
   real(R8P),    intent(inout)   :: elapsed !< Seconds.
   logical                       :: ok      !< Round trip exact.
   integer(I1P), allocatable     :: z(:)    !< zlib stream.
   integer(I4P), allocatable     :: out(:)  !< Inflated bytes, 0..255.
   integer(I4P)                  :: status  !< Inflate status.
   character(len=:), allocatable :: message !< Inflate message.
   integer(I4P)                  :: i       !< Counter.

   z = deflate(data, effort)
   call system_clock(t1)
   if (k >= 5) elapsed = elapsed + real(t1 - t0, R8P) / real(rate, R8P)
   packed = size(z, kind=I4P)
   call inflate(iand(int(z, I4P), 255_I4P), size(data, kind=I4P), out, status, message)
   ok = status == 0_I4P
   if (.not. ok) then
      write(error_unit, '(A)') 'inflate: '//message
      return
   endif
   ! inflate allocates at least one element: its first `size(data)` are the data
   ok = size(out) >= size(data)
   if (.not. ok) return
   do i = 1, size(data)
      if (out(i) /= iand(int(data(i), I4P), 255_I4P)) then
         ok = .false.
         return
      endif
   enddo
   endfunction round_trip

   subroutine make_input(k, data)
   !< Input `k`.
   integer(I4P),              intent(in)  :: k       !< Input.
   integer(I1P), allocatable, intent(out) :: data(:) !< Bytes.
   character(len=:), allocatable          :: text    !< Path data.
   character(len=48)                      :: line    !< One line of it.
   integer(I4P)                           :: i       !< Counter.
   integer(I4P)                           :: j       !< Counter.
   integer(I4P)                           :: p       !< Position.
   integer(I4P)                           :: v       !< A pixel value.
   integer(I8P)                           :: seed    !< Generator state.

   select case (k)
   case (1)
      allocate(data(0))
   case (2)
      data = [int(65, I1P)]
   case (3)
      allocate(data(1048576))
      data = 0_I1P
   case (4)
      allocate(data(300000))
      seed = 2463534242_I8P
      do i = 1, size(data)
         ! xorshift (Marsaglia), 32 bits kept in a 64-bit integer
         seed = iand(ieor(seed, shiftl(seed, 13)), 4294967295_I8P)
         seed = ieor(seed, shiftr(seed, 17))
         seed = iand(ieor(seed, shiftl(seed, 5)), 4294967295_I8P)
         data(i) = byte(int(iand(seed, 255_I8P), I4P))
      enddo
   case (5)
      allocate(character(len=10000 * 40) :: text)
      p = 0_I4P
      do i = 0, 9999
         write(line, '(A,F8.6,A,F8.6,A,F8.6,A,F8.6)') 'M', mod(i, 5000) / 5000.0_R8P, ',', &
            0.5_R8P + 0.5_R8P * sin(mod(i, 5000) / 300.0_R8P), ' L', (mod(i, 5000) + 1) / 5000.0_R8P, ',', &
            0.5_R8P + 0.5_R8P * sin((mod(i, 5000) + 1) / 300.0_R8P)
         text(p + 1:p + 39) = line(1:38)//new_line('a')
         p = p + 39_I4P
      enddo
      allocate(data(p))
      do i = 1, p
         data(i) = byte(iachar(text(i:i)))
      enddo
   case (6)
      allocate(data(3 * 400 * 400))
      p = 0_I4P
      do j = 0, 399
         do i = 0, 399
            v = int(127.0_R8P + 127.0_R8P * sin(0.03_R8P * i) * cos(0.03_R8P * j), I4P)
            data(p + 1:p + 3) = byte([v, modulo(3_I4P * v, 256_I4P), 255_I4P - v])
            p = p + 3_I4P
         enddo
      enddo
   case default
      allocate(data(400 * (1 + 4 * 400)))
      p = 0_I4P
      do j = 0, 399
         data(p + 1) = 0_I1P
         p = p + 1_I4P
         do i = 0, 399
            v = int(127.0_R8P + 127.0_R8P * sin(0.03_R8P * i) * cos(0.03_R8P * j), I4P)
            data(p + 1:p + 4) = byte([v, modulo(3_I4P * v, 256_I4P), 255_I4P - v, 255_I4P])
            p = p + 4_I4P
         enddo
      enddo
   endselect
   endsubroutine make_input

   elemental function byte(v) result(b)
   !< Byte of the unsigned value `v` (0..255).
   integer(I4P), intent(in) :: v !< Value.
   integer(I1P)             :: b !< Byte.

   b = int(v - merge(256_I4P, 0_I4P, v > 127_I4P), I1P)
   endfunction byte
endprogram foresight_deflate_test
