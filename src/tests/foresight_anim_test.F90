!< foresight_anim_test, verifies pure-Fortran animated GIF89a and lossless APNG encoders.
program foresight_anim_test
!< Unit test for `foresight_anim` and `encode_animation` (GIF89a & APNG without external tools).
use foresight, only : apng_write_animation, encode_animation, gif_write_animation
use foresight_png, only : png_write
use penf, only : I1P, I4P

implicit none
integer(I4P), parameter       :: W = 64_I4P, H = 48_I4P, NF = 6_I4P
integer(I4P), allocatable     :: frames(:,:,:,:), grad_frames(:,:,:,:)
integer(I1P), allocatable     :: b_gif(:), b_apng(:), b_gif2(:), b_apng2(:)
integer(I4P)                  :: f, x, y, ios, sz_gif, sz_apng, u
character(len=:), allocatable :: msg, fp
character(len=16)             :: num
character(len=*), parameter   :: FGIF  = '/tmp/foresight_anim_test_exact.gif'
character(len=*), parameter   :: FAPNG = '/tmp/foresight_anim_test_exact.apng'
character(len=*), parameter   :: FGIFG = '/tmp/foresight_anim_test_grad.gif'
character(len=*), parameter   :: FGIFB = '/tmp/foresight_anim_test_batch.gif'
character(len=*), parameter   :: FAPNB = '/tmp/foresight_anim_test_batch.apng'

! 1. Exact <=256-color animated frames (moving colored square on dark background)
allocate(frames(4, W, H, NF), grad_frames(4, W, H, NF))
do f = 1_I4P, NF
   do y = 1_I4P, H
      do x = 1_I4P, W
         frames(:, x, y, f) = [20_I4P, 30_I4P, 50_I4P, 255_I4P]
         if (x >= 4_I4P * f .and. x < 4_I4P * f + 14_I4P .and. y >= 12_I4P .and. y < 34_I4P) then
            frames(:, x, y, f) = [230_I4P, 40_I4P * f - 20_I4P, 255_I4P - 35_I4P * f, 255_I4P]
         endif
         ! Smooth 24-bit gradient (>256 unique colors -> exercises median-cut quantizer & 5-bit LUT)
         grad_frames(1, x, y, f) = min(255_I4P, (x - 1_I4P) * 4_I4P)
         grad_frames(2, x, y, f) = min(255_I4P, (y - 1_I4P) * 5_I4P)
         grad_frames(3, x, y, f) = min(255_I4P, (f - 1_I4P) * 50_I4P)
         grad_frames(4, x, y, f) = 255_I4P
      enddo
   enddo
enddo

! Write GIF & APNG directly
call gif_write_animation(FGIF, frames, fps=12_I4P, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) call fail('gif_write_animation: '//msg)
call apng_write_animation(FAPNG, frames, fps=12_I4P, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) call fail('apng_write_animation: '//msg)
call gif_write_animation(FGIFG, grad_frames, fps=10_I4P, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) call fail('gif_write_animation (grad): '//msg)

! Verify signatures and determinism
call read_bytes(FGIF, b_gif, sz_gif)
call read_bytes(FAPNG, b_apng, sz_apng)
if (sz_gif < 800_I4P) call fail('GIF too small')
if (sz_apng < 400_I4P) call fail('APNG too small')
if (achar(iand(int(b_gif(1), I4P), 255_I4P)) /= 'G' .or. &
    achar(iand(int(b_gif(6), I4P), 255_I4P)) /= 'a' .or. &
    iand(int(b_gif(sz_gif), I4P), 255_I4P) /= 59_I4P) then
   call fail('GIF89a header/trailer mismatch')
endif
if (iand(int(b_apng(1), I4P), 255_I4P) /= 137_I4P .or. &
    achar(iand(int(b_apng(2), I4P), 255_I4P)) /= 'P') then
   call fail('APNG PNG signature mismatch')
endif
if (.not. has_ascii(b_apng, 'acTL') .or. .not. has_ascii(b_apng, 'fcTL') .or. .not. has_ascii(b_apng, 'fdAT')) then
   call fail('APNG missing acTL/fcTL/fdAT chunks')
endif

! 2. Write numbered PNGs and verify `encode_animation` dispatches to pure Fortran (zero ffmpeg!)
do f = 1_I4P, NF
   write(num, '(I4.4)') f
   fp = '/tmp/fs_anim_fr_'//trim(num)//'.png'
   call png_write(fp, frames(:, :, :, f), iostat=ios, iomsg=msg)
   if (ios /= 0_I4P) call fail('png_write frame: '//msg)
enddo
call encode_animation('/tmp', 'fs_anim_fr', FGIFB, ios, msg, fps=12_I4P)
if (ios /= 0_I4P) call fail('encode_animation .gif: '//msg)
call encode_animation('/tmp', 'fs_anim_fr', FAPNB, ios, msg, fps=12_I4P)
if (ios /= 0_I4P) call fail('encode_animation .apng: '//msg)

call read_bytes(FGIFB, b_gif2, ios)
call read_bytes(FAPNB, b_apng2, ios)
if (size(b_gif) /= size(b_gif2) .or. any(b_gif /= b_gif2)) call fail('batch GIF not byte-identical to direct GIF')
if (size(b_apng) /= size(b_apng2) .or. any(b_apng /= b_apng2)) call fail('batch APNG not byte-identical to direct APNG')

! Clean up temporary PNGs (leave FGIF/FAPNG/FGIFG only if env var requests, else clean all)
do f = 1_I4P, NF
   write(num, '(I4.4)') f
   call rm_file('/tmp/fs_anim_fr_'//trim(num)//'.png')
enddo
call rm_file(FGIFB)
call rm_file(FAPNB)
call rm_file(FGIF)
call rm_file(FAPNG)
call rm_file(FGIFG)

write(*, '(A,I0,A,I0,A)') 'PASS foresight_anim_test (gif=', sz_gif, 'B, apng=', sz_apng, 'B, zero-ffmpeg batch exact)'

contains
   subroutine read_bytes(path, arr, sz)
   character(len=*),          intent(in)  :: path
   integer(I1P), allocatable, intent(out) :: arr(:)
   integer(I4P),              intent(out) :: sz
   integer(I4P)                           :: lu, st

   open(newunit=lu, file=path, access='stream', form='unformatted', action='read', status='old', iostat=st)
   if (st /= 0_I4P) call fail('cannot open '//path)
   inquire(unit=lu, size=sz)
   allocate(arr(max(sz, 0_I4P)))
   if (sz > 0_I4P) read(lu, iostat=st) arr
   close(lu)
   if (st /= 0_I4P) call fail('cannot read '//path)
   endsubroutine read_bytes

   logical function has_ascii(arr, needle)
   integer(I1P),     intent(in) :: arr(:)
   character(len=*), intent(in) :: needle
   integer(I4P)                 :: i, k, n, m
   logical                      :: ok

   has_ascii = .false.
   n = size(arr, kind=I4P) ; m = len(needle, kind=I4P)
   do i = 1_I4P, n - m + 1_I4P
      ok = .true.
      do k = 1_I4P, m
         if (iand(int(arr(i + k - 1_I4P), I4P), 255_I4P) /= iachar(needle(k:k))) then
            ok = .false. ; exit
         endif
      enddo
      if (ok) then
         has_ascii = .true. ; return
      endif
   enddo
   endfunction has_ascii

   subroutine rm_file(path)
   character(len=*), intent(in) :: path
   integer(I4P)                 :: st
   open(newunit=u, file=path, status='old', iostat=st)
   if (st == 0_I4P) close(u, status='delete')
   endsubroutine rm_file

   subroutine fail(reason)
   character(len=*), intent(in) :: reason
   write(*, '(A)') 'FAIL foresight_anim_test: '//trim(reason)
   error stop 1
   endsubroutine fail
endprogram foresight_anim_test
