!< foresight_anim, zero-dependency pure-Fortran animated GIF89a and lossless APNG encoder.
module foresight_anim
!< foresight_anim, zero-dependency pure-Fortran animated GIF89a and lossless APNG encoder.
!<
!< Produces standard animated `.gif` (GIF89a with global median-cut 256-color palette, optional 2x2 Bayer dithering,
!< variable-width LZW compression, and NETSCAPE2.0 looping) and lossless 24-bit RGBA `.apng` (PNG `acTL` + `fcTL` +
!< `IDAT` + `fdAT` chunks compressed with `foresight_deflate`) with zero external executables (`ffmpeg`, `convert`,
!< `gifsicle`) and zero external runtime libraries.
use foresight_deflate, only : deflate
use foresight_png, only : png_read
use foresight_sys, only : publish_file, temp_file_path
use penf, only : I1P, I4P, I8P, R8P

implicit none
private
public :: apng_write_animation
public :: apng_write_from_pngs
public :: gif_write_animation
public :: gif_write_from_pngs

type :: byte_buf_t
   !< Dynamically growing byte buffer (`integer(I1P)`).
   integer(I4P)              :: n   = 0_I4P
   integer(I4P)              :: cap = 0_I4P
   integer(I1P), allocatable :: d(:)
endtype byte_buf_t

type :: color_bin_t
   !< Aggregated 5-bit color histogram bin with exact pixel-weighted RGB sums.
   integer(I8P) :: cnt = 0_I8P
   integer(I8P) :: sr  = 0_I8P
   integer(I8P) :: sg  = 0_I8P
   integer(I8P) :: sb  = 0_I8P
   integer(I4P) :: r   = 0_I4P
   integer(I4P) :: g   = 0_I4P
   integer(I4P) :: b   = 0_I4P
endtype color_bin_t

type :: mcut_box_t
   !< Median-cut slice `[lo, hi]` into sorted `color_bin_t` array.
   integer(I4P) :: lo   = 1_I4P
   integer(I4P) :: hi   = 0_I4P
   integer(I4P) :: span = 0_I4P
   integer(I4P) :: axis = 1_I4P
   integer(I8P) :: cnt  = 0_I8P
endtype mcut_box_t

contains
   !--- Public GIF89a API ----------------------------------------------------------------------------------------------

   subroutine gif_write_animation(file, frames_rgba, fps, iostat, iomsg, loop_count, dither)
   !< Encode `frames_rgba(4, width, height, nframes)` (`0..255`) into a standalone animated GIF89a file.
   character(len=*),              intent(in)           :: file
   integer(I4P),                  intent(in)           :: frames_rgba(:,:,:,:)
   integer(I4P),                  intent(in)           :: fps
   integer(I4P),                  intent(out)          :: iostat
   character(len=:), allocatable, intent(out)          :: iomsg
   integer(I4P),                  intent(in), optional :: loop_count
   logical,                       intent(in), optional :: dither
   integer(I4P)                                        :: w, h, nf, loops, delay_cs, f, x, y, r, g, b, bi
   integer(I4P)                                        :: pal(3, 0:255), n_pal
   integer(I4P)                                        :: lut5(0:31, 0:31, 0:31)
   integer(I4P), allocatable                           :: idx_img(:)
   logical                                             :: do_dither, exact_pal
   type(byte_buf_t)                                    :: out
   integer(I4P), parameter                             :: BAYER2(0:1, 0:1) = reshape([-2, 3, 2, -1], [2, 2])

   iostat = 0_I4P ; iomsg = ''
   w = size(frames_rgba, 2, kind=I4P)
   h = size(frames_rgba, 3, kind=I4P)
   nf = size(frames_rgba, 4, kind=I4P)
   if (size(frames_rgba, 1, kind=I4P) < 3_I4P .or. w < 1_I4P .or. h < 1_I4P .or. nf < 1_I4P) then
      iostat = 1_I4P ; iomsg = 'gif_write_animation: invalid frame dimensions' ; return
   endif
   if (w > 65535_I4P .or. h > 65535_I4P) then
      iostat = 1_I4P ; iomsg = 'gif_write_animation: GIF dimensions exceed 65535' ; return
   endif
   loops = 0_I4P ; if (present(loop_count)) loops = max(0_I4P, min(loop_count, 65535_I4P))
   delay_cs = max(1_I4P, nint(100.0_R8P / real(max(fps, 1_I4P), R8P), I4P))
   do_dither = .true. ; if (present(dither)) do_dither = dither

   call build_global_palette(frames_rgba, w, h, nf, pal, n_pal, exact_pal, lut5)
   if (exact_pal) do_dither = .false.

   call buf_init(out, max(4096_I4P, w * h * nf / 4_I4P))
   ! GIF89a header + Logical Screen Descriptor (256-entry global color table)
   call buf_push_str(out, 'GIF89a')
   call buf_push_le16(out, w)
   call buf_push_le16(out, h)
   call buf_push_u8(out, 247_I4P) ! GCT=1, CR=7, sort=0, size=7 (256 colors)
   call buf_push_u8(out, 0_I4P)   ! background index
   call buf_push_u8(out, 0_I4P)   ! pixel aspect ratio
   ! Global Color Table (256 * 3 bytes)
   do f = 0_I4P, 255_I4P
      call buf_push_u8(out, pal(1, f))
      call buf_push_u8(out, pal(2, f))
      call buf_push_u8(out, pal(3, f))
   enddo
   ! NETSCAPE2.0 looping application extension
   if (nf > 1_I4P) then
      call buf_push_u8(out, 33_I4P)  ! 0x21
      call buf_push_u8(out, 255_I4P) ! 0xFF
      call buf_push_u8(out, 11_I4P)  ! 0x0B
      call buf_push_str(out, 'NETSCAPE2.0')
      call buf_push_u8(out, 3_I4P)
      call buf_push_u8(out, 1_I4P)
      call buf_push_le16(out, loops)
      call buf_push_u8(out, 0_I4P)
   endif

   allocate(idx_img(w * h))
   do f = 1_I4P, nf
      ! Map RGBA frame to palette indices (row-major top-to-bottom)
      bi = 0_I4P
      do y = 1_I4P, h
         do x = 1_I4P, w
            bi = bi + 1_I4P
            r = min(255_I4P, max(0_I4P, frames_rgba(1, x, y, f)))
            g = min(255_I4P, max(0_I4P, frames_rgba(2, x, y, f)))
            b = min(255_I4P, max(0_I4P, frames_rgba(3, x, y, f)))
            if (exact_pal) then
               idx_img(bi) = nearest_palette_exact(r, g, b, pal, n_pal)
            else
               if (do_dither) then
                  r = min(255_I4P, max(0_I4P, r + BAYER2(iand(x, 1_I4P), iand(y, 1_I4P))))
                  g = min(255_I4P, max(0_I4P, g + BAYER2(iand(x, 1_I4P), iand(y, 1_I4P))))
                  b = min(255_I4P, max(0_I4P, b + BAYER2(iand(x, 1_I4P), iand(y, 1_I4P))))
               endif
               idx_img(bi) = lut5(shiftr(r, 3), shiftr(g, 3), shiftr(b, 3))
            endif
         enddo
      enddo

      ! Graphic Control Extension
      call buf_push_u8(out, 33_I4P)  ! 0x21
      call buf_push_u8(out, 249_I4P) ! 0xF9
      call buf_push_u8(out, 4_I4P)
      call buf_push_u8(out, 4_I4P)   ! disposal=1 (do not dispose), no transparency
      call buf_push_le16(out, delay_cs)
      call buf_push_u8(out, 0_I4P)
      call buf_push_u8(out, 0_I4P)

      ! Image Descriptor
      call buf_push_u8(out, 44_I4P)  ! 0x2C
      call buf_push_le16(out, 0_I4P)
      call buf_push_le16(out, 0_I4P)
      call buf_push_le16(out, w)
      call buf_push_le16(out, h)
      call buf_push_u8(out, 0_I4P)   ! no local table, non-interlaced

      ! LZW compressed image data (min_code_size = 8)
      call gif_lzw_encode(idx_img, w * h, out)
   enddo
   call buf_push_u8(out, 59_I4P) ! 0x3B trailer

   call write_bytes_atomic(trim(file), out%d(1:out%n), iostat, iomsg)
   endsubroutine gif_write_animation

   subroutine gif_write_from_pngs(file, png_files, fps, iostat, iomsg, loop_count, dither)
   !< Read a list of PNG frame paths and encode them into a pure-Fortran animated GIF89a file.
   character(len=*),              intent(in)           :: file
   character(len=*),              intent(in)           :: png_files(:)
   integer(I4P),                  intent(in)           :: fps
   integer(I4P),                  intent(out)          :: iostat
   character(len=:), allocatable, intent(out)          :: iomsg
   integer(I4P),                  intent(in), optional :: loop_count
   logical,                       intent(in), optional :: dither
   integer(I4P), allocatable                           :: frames(:,:,:,:)

   call load_png_frames(png_files, frames, iostat, iomsg)
   if (iostat /= 0_I4P) return
   call gif_write_animation(file, frames, fps, iostat, iomsg, loop_count=loop_count, dither=dither)
   endsubroutine gif_write_from_pngs

   !--- Public Lossless APNG API ---------------------------------------------------------------------------------------

   subroutine apng_write_animation(file, frames_rgba, fps, iostat, iomsg, loop_count, effort)
   !< Encode `frames_rgba(4, width, height, nframes)` (`0..255`) into a lossless 24-bit RGBA APNG file.
   character(len=*),              intent(in)           :: file
   integer(I4P),                  intent(in)           :: frames_rgba(:,:,:,:)
   integer(I4P),                  intent(in)           :: fps
   integer(I4P),                  intent(out)          :: iostat
   character(len=:), allocatable, intent(out)          :: iomsg
   integer(I4P),                  intent(in), optional :: loop_count
   integer(I4P),                  intent(in), optional :: effort
   integer(I4P)                                        :: w, h, nf, loops, den, seq, f, r, p
   integer(I1P), allocatable                           :: raw(:), zlib(:), fdat(:)
   integer(I1P)                                        :: ihdr(13), actl(8), fctl(26)
   integer(I8P)                                        :: crctab(0:255)
   type(byte_buf_t)                                    :: out
   integer(I4P), parameter                             :: PNG_SIG(8) = [137, 80, 78, 71, 13, 10, 26, 10]

   iostat = 0_I4P ; iomsg = ''
   w = size(frames_rgba, 2, kind=I4P)
   h = size(frames_rgba, 3, kind=I4P)
   nf = size(frames_rgba, 4, kind=I4P)
   if (size(frames_rgba, 1, kind=I4P) < 4_I4P .or. w < 1_I4P .or. h < 1_I4P .or. nf < 1_I4P) then
      iostat = 1_I4P ; iomsg = 'apng_write_animation: invalid RGBA frame dimensions' ; return
   endif
   loops = 0_I4P ; if (present(loop_count)) loops = max(0_I4P, loop_count)
   den = max(1_I4P, min(fps, 65535_I4P))

   call init_crc32_table(crctab)
   call buf_init(out, max(4096_I4P, w * h * nf))
   do f = 1_I4P, 8_I4P
      call buf_push_u8(out, PNG_SIG(f))
   enddo

   ! IHDR chunk: 8-bit RGBA
   ihdr(1:4) = be32(w)
   ihdr(5:8) = be32(h)
   ihdr(9:13) = [u8_byte(8_I4P), u8_byte(6_I4P), u8_byte(0_I4P), u8_byte(0_I4P), u8_byte(0_I4P)]
   call push_png_chunk(out, 'IHDR', ihdr, crctab)

   ! acTL chunk: num_frames, num_plays (0 = infinite)
   actl(1:4) = be32(nf)
   actl(5:8) = be32(loops)
   call push_png_chunk(out, 'acTL', actl, crctab)

   allocate(raw(h * (1_I4P + 4_I4P * w)))
   seq = 0_I4P
   do f = 1_I4P, nf
      ! fcTL chunk (26 bytes)
      fctl(1:4)   = be32(seq) ; seq = seq + 1_I4P
      fctl(5:8)   = be32(w)
      fctl(9:12)  = be32(h)
      fctl(13:16) = be32(0_I4P) ! x_offset
      fctl(17:20) = be32(0_I4P) ! y_offset
      fctl(21:22) = be16(1_I4P) ! delay_num = 1
      fctl(23:24) = be16(den)   ! delay_den = fps
      fctl(25)    = u8_byte(0_I4P) ! APNG_DISPOSE_OP_NONE
      fctl(26)    = u8_byte(0_I4P) ! APNG_BLEND_OP_SOURCE
      call push_png_chunk(out, 'fcTL', fctl, crctab)

      p = 0_I4P
      do r = 1_I4P, h
         raw(p + 1_I4P) = 0_I1P
         raw(p + 2_I4P:p + 1_I4P + 4_I4P * w) = u8_byte(reshape(frames_rgba(1:4, :, r, f), [4_I4P * w]))
         p = p + 1_I4P + 4_I4P * w
      enddo
      zlib = deflate(raw, effort)

      if (f == 1_I4P) then
         call push_png_chunk(out, 'IDAT', zlib, crctab)
      else
         allocate(fdat(4_I4P + size(zlib, kind=I4P)))
         fdat(1:4) = be32(seq) ; seq = seq + 1_I4P
         fdat(5:)  = zlib
         call push_png_chunk(out, 'fdAT', fdat, crctab)
         deallocate(fdat)
      endif
      deallocate(zlib)
   enddo

   call push_png_chunk(out, 'IEND', [integer(I1P) ::], crctab)
   call write_bytes_atomic(trim(file), out%d(1:out%n), iostat, iomsg)
   endsubroutine apng_write_animation

   subroutine apng_write_from_pngs(file, png_files, fps, iostat, iomsg, loop_count, effort)
   !< Read a list of PNG frame paths and encode them into a pure-Fortran lossless APNG file.
   character(len=*),              intent(in)           :: file
   character(len=*),              intent(in)           :: png_files(:)
   integer(I4P),                  intent(in)           :: fps
   integer(I4P),                  intent(out)          :: iostat
   character(len=:), allocatable, intent(out)          :: iomsg
   integer(I4P),                  intent(in), optional :: loop_count
   integer(I4P),                  intent(in), optional :: effort
   integer(I4P), allocatable                           :: frames(:,:,:,:)

   call load_png_frames(png_files, frames, iostat, iomsg)
   if (iostat /= 0_I4P) return
   call apng_write_animation(file, frames, fps, iostat, iomsg, loop_count=loop_count, effort=effort)
   endsubroutine apng_write_from_pngs

   !--- Frame Loader ---------------------------------------------------------------------------------------------------

   subroutine load_png_frames(png_files, frames, iostat, iomsg)
   character(len=*),              intent(in)  :: png_files(:)
   integer(I4P), allocatable,     intent(out) :: frames(:,:,:,:)
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   integer(I4P), allocatable                  :: img(:,:,:)
   integer(I4P)                               :: nf, f, w, h

   iostat = 0_I4P ; iomsg = ''
   nf = size(png_files, kind=I4P)
   if (nf < 1_I4P) then
      iostat = 1_I4P ; iomsg = 'anim: no input PNG frames provided' ; return
   endif
   do f = 1_I4P, nf
      call png_read(trim(png_files(f)), img, iostat, iomsg)
      if (iostat /= 0_I4P) return
      if (f == 1_I4P) then
         w = size(img, 2, kind=I4P) ; h = size(img, 3, kind=I4P)
         allocate(frames(4, w, h, nf))
      else
         if (size(img, 2, kind=I4P) /= w .or. size(img, 3, kind=I4P) /= h) then
            iostat = 1_I4P
            iomsg = 'anim: frame "'//trim(png_files(f))//'" dimensions differ from first frame'
            return
         endif
      endif
      frames(:, :, :, f) = img
      deallocate(img)
   enddo
   endsubroutine load_png_frames

   !--- Global 256-Color Median-Cut Quantizer --------------------------------------------------------------------------

   subroutine build_global_palette(frames, w, h, nf, pal, n_pal, exact_pal, lut5)
   !< Build a 256-color global palette (exact if `<= 256` unique RGB colors, else median-cut on 5-bit histogram).
   integer(I4P), intent(in)  :: frames(:,:,:,:), w, h, nf
   integer(I4P), intent(out) :: pal(3, 0:255), n_pal
   logical,      intent(out) :: exact_pal
   integer(I4P), intent(out) :: lut5(0:31, 0:31, 0:31)
   integer(I8P), allocatable :: hcnt(:), hsr(:), hsg(:), hsb(:)
   type(color_bin_t), allocatable :: bins(:)
   type(mcut_box_t)          :: boxes(256)
   integer(I4P)              :: f, x, y, r, g, b, key, nbins, nb, i, best_b, best_sc, mid, dr, dg, db, d2, best_d, best_i
   integer(I4P)              :: ex_rgb(3, 256), n_ex, k, r5, g5, b5, rc, gc, bc
   integer(I8P)              :: tot_c, acc_c, sr, sg, sb

   pal = 0_I4P
   ! Fast check for exact <= 256 unique colors (lossless synthetic/UI animations)
   exact_pal = .true.
   n_ex = 0_I4P
   outer_ex: do f = 1_I4P, nf
      do y = 1_I4P, h
         do x = 1_I4P, w
            r = min(255_I4P, max(0_I4P, frames(1, x, y, f)))
            g = min(255_I4P, max(0_I4P, frames(2, x, y, f)))
            b = min(255_I4P, max(0_I4P, frames(3, x, y, f)))
            do k = 1_I4P, n_ex
               if (ex_rgb(1, k) == r .and. ex_rgb(2, k) == g .and. ex_rgb(3, k) == b) goto 10
            enddo
            if (n_ex == 256_I4P) then
               exact_pal = .false.
               exit outer_ex
            endif
            n_ex = n_ex + 1_I4P
            ex_rgb(:, n_ex) = [r, g, b]
10          continue
         enddo
      enddo
   enddo outer_ex

   if (exact_pal .and. n_ex > 0_I4P) then
      n_pal = n_ex
      do k = 1_I4P, n_ex
         pal(:, k - 1_I4P) = ex_rgb(:, k)
      enddo
      lut5 = 0_I4P
      return
   endif

   ! 5-bit per channel histogram (32*32*32 = 32768 bins)
   allocate(hcnt(0:32767), hsr(0:32767), hsg(0:32767), hsb(0:32767))
   hcnt = 0_I8P ; hsr = 0_I8P ; hsg = 0_I8P ; hsb = 0_I8P
   do f = 1_I4P, nf
      do y = 1_I4P, h
         do x = 1_I4P, w
            r = min(255_I4P, max(0_I4P, frames(1, x, y, f)))
            g = min(255_I4P, max(0_I4P, frames(2, x, y, f)))
            b = min(255_I4P, max(0_I4P, frames(3, x, y, f)))
            key = ior(ior(shiftl(shiftr(r, 3), 10), shiftl(shiftr(g, 3), 5)), shiftr(b, 3))
            hcnt(key) = hcnt(key) + 1_I8P
            hsr(key)  = hsr(key)  + int(r, I8P)
            hsg(key)  = hsg(key)  + int(g, I8P)
            hsb(key)  = hsb(key)  + int(b, I8P)
         enddo
      enddo
   enddo

   nbins = 0_I4P
   do key = 0_I4P, 32767_I4P
      if (hcnt(key) > 0_I8P) nbins = nbins + 1_I4P
   enddo
   allocate(bins(max(nbins, 1_I4P)))
   i = 0_I4P
   do key = 0_I4P, 32767_I4P
      if (hcnt(key) > 0_I8P) then
         i = i + 1_I4P
         bins(i)%cnt = hcnt(key)
         bins(i)%sr  = hsr(key) ; bins(i)%sg = hsg(key) ; bins(i)%sb = hsb(key)
         bins(i)%r   = int(hsr(key) / hcnt(key), I4P)
         bins(i)%g   = int(hsg(key) / hcnt(key), I4P)
         bins(i)%b   = int(hsb(key) / hcnt(key), I4P)
      endif
   enddo
   deallocate(hcnt, hsr, hsg, hsb)

   ! Median-cut splitting up to 256 boxes
   nb = 1_I4P
   boxes(1)%lo = 1_I4P ; boxes(1)%hi = nbins
   call update_box(bins, boxes(1))
   do while (nb < 256_I4P)
      best_b = 0_I4P ; best_sc = 0_I4P
      do i = 1_I4P, nb
         if (boxes(i)%hi > boxes(i)%lo .and. boxes(i)%span > best_sc) then
            best_sc = boxes(i)%span ; best_b = i
         endif
      enddo
      if (best_b == 0_I4P) exit
      call sort_bins_axis(bins, boxes(best_b)%lo, boxes(best_b)%hi, boxes(best_b)%axis)
      tot_c = boxes(best_b)%cnt / 2_I8P
      acc_c = 0_I8P
      mid = boxes(best_b)%lo
      do i = boxes(best_b)%lo, boxes(best_b)%hi - 1_I4P
         acc_c = acc_c + bins(i)%cnt
         mid = i
         if (acc_c >= tot_c) exit
      enddo
      nb = nb + 1_I4P
      boxes(nb)%lo = mid + 1_I4P
      boxes(nb)%hi = boxes(best_b)%hi
      boxes(best_b)%hi = mid
      call update_box(bins, boxes(best_b))
      call update_box(bins, boxes(nb))
   enddo

   n_pal = nb
   do i = 1_I4P, nb
      sr = 0_I8P ; sg = 0_I8P ; sb = 0_I8P ; tot_c = 0_I8P
      do k = boxes(i)%lo, boxes(i)%hi
         sr = sr + bins(k)%sr ; sg = sg + bins(k)%sg ; sb = sb + bins(k)%sb
         tot_c = tot_c + bins(k)%cnt
      enddo
      if (tot_c > 0_I8P) then
         pal(1, i - 1_I4P) = min(255_I4P, max(0_I4P, int((sr + tot_c / 2_I8P) / tot_c, I4P)))
         pal(2, i - 1_I4P) = min(255_I4P, max(0_I4P, int((sg + tot_c / 2_I8P) / tot_c, I4P)))
         pal(3, i - 1_I4P) = min(255_I4P, max(0_I4P, int((sb + tot_c / 2_I8P) / tot_c, I4P)))
      endif
   enddo

   ! Precompute 32x32x32 nearest-palette lookup table
   do b5 = 0_I4P, 31_I4P
      bc = b5 * 8_I4P + 4_I4P
      do g5 = 0_I4P, 31_I4P
         gc = g5 * 8_I4P + 4_I4P
         do r5 = 0_I4P, 31_I4P
            rc = r5 * 8_I4P + 4_I4P
            best_d = huge(1_I4P) ; best_i = 0_I4P
            do i = 0_I4P, n_pal - 1_I4P
               dr = rc - pal(1, i) ; dg = gc - pal(2, i) ; db = bc - pal(3, i)
               d2 = dr * dr + dg * dg + db * db
               if (d2 < best_d) then
                  best_d = d2 ; best_i = i
                  if (d2 == 0_I4P) exit
               endif
            enddo
            lut5(r5, g5, b5) = best_i
         enddo
      enddo
   enddo
   endsubroutine build_global_palette

   pure function nearest_palette_exact(r, g, b, pal, n_pal) result(idx)
   integer(I4P), intent(in) :: r, g, b, pal(3, 0:255), n_pal
   integer(I4P)             :: idx, i, dr, dg, db, d2, best

   idx = 0_I4P ; best = huge(1_I4P)
   do i = 0_I4P, n_pal - 1_I4P
      dr = r - pal(1, i) ; dg = g - pal(2, i) ; db = b - pal(3, i)
      d2 = dr * dr + dg * dg + db * db
      if (d2 < best) then
         best = d2 ; idx = i
         if (d2 == 0_I4P) return
      endif
   enddo
   endfunction nearest_palette_exact

   pure subroutine update_box(bins, box)
   type(color_bin_t), intent(in)    :: bins(:)
   type(mcut_box_t),  intent(inout) :: box
   integer(I4P)                     :: i, r0, r1, g0, g1, b0, b1, sr, sg, sb

   r0 = 255_I4P ; r1 = 0_I4P ; g0 = 255_I4P ; g1 = 0_I4P ; b0 = 255_I4P ; b1 = 0_I4P
   box%cnt = 0_I8P
   do i = box%lo, box%hi
      r0 = min(r0, bins(i)%r) ; r1 = max(r1, bins(i)%r)
      g0 = min(g0, bins(i)%g) ; g1 = max(g1, bins(i)%g)
      b0 = min(b0, bins(i)%b) ; b1 = max(b1, bins(i)%b)
      box%cnt = box%cnt + bins(i)%cnt
   enddo
   sr = r1 - r0 ; sg = g1 - g0 ; sb = b1 - b0
   if (sr >= sg .and. sr >= sb) then
      box%axis = 1_I4P ; box%span = sr
   elseif (sg >= sb) then
      box%axis = 2_I4P ; box%span = sg
   else
      box%axis = 3_I4P ; box%span = sb
   endif
   endsubroutine update_box

   subroutine sort_bins_axis(bins, lo, hi, axis)
   !< Iterative quicksort of `bins(lo:hi)` along channel `axis` (`1=r, 2=g, 3=b`).
   type(color_bin_t), intent(inout) :: bins(:)
   integer(I4P),      intent(in)    :: lo, hi, axis
   integer(I4P)                     :: stk_l(64), stk_r(64), top, l, r, i, j, piv
   type(color_bin_t)                :: tmp

   if (lo >= hi) return
   top = 1_I4P ; stk_l(1) = lo ; stk_r(1) = hi
   do while (top > 0_I4P)
      l = stk_l(top) ; r = stk_r(top) ; top = top - 1_I4P
      do while (l < r)
         piv = bin_ch(bins((l + r) / 2_I4P), axis)
         i = l ; j = r
         do
            do while (bin_ch(bins(i), axis) < piv) ; i = i + 1_I4P ; enddo
            do while (bin_ch(bins(j), axis) > piv) ; j = j - 1_I4P ; enddo
            if (i <= j) then
               tmp = bins(i) ; bins(i) = bins(j) ; bins(j) = tmp
               i = i + 1_I4P ; j = j - 1_I4P
            endif
            if (i > j) exit
         enddo
         if (j - l < r - i) then
            if (i < r) then
               top = top + 1_I4P ; stk_l(top) = i ; stk_r(top) = r
            endif
            r = j
         else
            if (l < j) then
               top = top + 1_I4P ; stk_l(top) = l ; stk_r(top) = j
            endif
            l = i
         endif
      enddo
   enddo
   endsubroutine sort_bins_axis

   pure integer(I4P) function bin_ch(b, axis)
   type(color_bin_t), intent(in) :: b
   integer(I4P),      intent(in) :: axis
   select case (axis)
   case (1_I4P) ; bin_ch = b%r
   case (2_I4P) ; bin_ch = b%g
   case default ; bin_ch = b%b
   endselect
   endfunction bin_ch

   !--- GIF89a Variable-Width LZW Encoder ------------------------------------------------------------------------------

   subroutine gif_lzw_encode(pixels, npix, out)
   !< Standard GIF89a variable-width LZW encoder (`min_code_size = 8`, max 12 bits, clear reset at 4096).
   integer(I4P),     intent(in)    :: pixels(:), npix
   type(byte_buf_t), intent(inout) :: out
   integer(I4P), parameter         :: HSIZE = 8192_I4P, HMASK = 8191_I4P
   integer(I4P), parameter         :: CLEAR_CODE = 256_I4P, EOI_CODE = 257_I4P
   integer(I4P)                    :: hkey(0:HSIZE-1), hval(0:HSIZE-1), hgen(0:HSIZE-1)
   integer(I4P)                    :: gen, next_code, code_size, limit, prefix, p, c, key, h, found
   integer(I4P)                    :: bit_buf, bit_cnt, sub_len
   integer(I1P)                    :: sub_blk(255)

   call buf_push_u8(out, 8_I4P) ! LZW minimum code size = 8
   hgen = 0_I4P ; gen = 1_I4P
   next_code = 258_I4P ; code_size = 9_I4P ; limit = 512_I4P
   bit_buf = 0_I4P ; bit_cnt = 0_I4P ; sub_len = 0_I4P

   call emit_code(CLEAR_CODE)
   if (npix < 1_I4P) then
      call emit_code(EOI_CODE)
      call flush_bits()
      call buf_push_u8(out, 0_I4P)
      return
   endif

   prefix = pixels(1)
   do p = 2_I4P, npix
      c = pixels(p)
      key = ior(shiftl(prefix, 8), c)
      h = iand(ieor(shiftl(c, 5), prefix), HMASK)
      found = -1_I4P
      do
         if (hgen(h) /= gen) exit
         if (hkey(h) == key) then
            found = hval(h)
            exit
         endif
         h = iand(h + 1_I4P, HMASK)
      enddo

      if (found >= 0_I4P) then
         prefix = found
      else
         call emit_code(prefix)
         if (next_code < 4096_I4P) then
            hgen(h) = gen ; hkey(h) = key ; hval(h) = next_code
            next_code = next_code + 1_I4P
            if (next_code > limit .and. code_size < 12_I4P) then
               code_size = code_size + 1_I4P
               limit = limit * 2_I4P
            endif
         else
            call emit_code(CLEAR_CODE)
            gen = gen + 1_I4P
            if (gen > 1000000000_I4P) then
               hgen = 0_I4P ; gen = 1_I4P
            endif
            next_code = 258_I4P ; code_size = 9_I4P ; limit = 512_I4P
         endif
         prefix = c
      endif
   enddo

   call emit_code(prefix)
   call emit_code(EOI_CODE)
   call flush_bits()
   call buf_push_u8(out, 0_I4P) ! block terminator

   contains
      subroutine emit_code(code)
      integer(I4P), intent(in) :: code
      bit_buf = ior(bit_buf, shiftl(code, bit_cnt))
      bit_cnt = bit_cnt + code_size
      do while (bit_cnt >= 8_I4P)
         sub_len = sub_len + 1_I4P
         sub_blk(sub_len) = u8_byte(iand(bit_buf, 255_I4P))
         if (sub_len == 255_I4P) call flush_sub_block()
         bit_buf = shiftr(bit_buf, 8)
         bit_cnt = bit_cnt - 8_I4P
      enddo
      endsubroutine emit_code

      subroutine flush_bits()
      if (bit_cnt > 0_I4P) then
         sub_len = sub_len + 1_I4P
         sub_blk(sub_len) = u8_byte(iand(bit_buf, 255_I4P))
         bit_buf = 0_I4P ; bit_cnt = 0_I4P
      endif
      if (sub_len > 0_I4P) call flush_sub_block()
      endsubroutine flush_bits

      subroutine flush_sub_block()
      call buf_push_u8(out, sub_len)
      call buf_push_bytes(out, sub_blk(1:sub_len))
      sub_len = 0_I4P
      endsubroutine flush_sub_block
   endsubroutine gif_lzw_encode

   !--- PNG / APNG Chunk & CRC-32 Helpers (LFortran-clean, zero BOZ) ---------------------------------------------------

   pure subroutine init_crc32_table(tab)
   integer(I8P), intent(out) :: tab(0:255)
   integer(I8P), parameter   :: POLY = 3988292384_I8P ! 0xEDB88320
   integer(I4P)              :: n, k
   integer(I8P)              :: c

   do n = 0_I4P, 255_I4P
      c = int(n, I8P)
      do k = 1_I4P, 8_I4P
         if (btest(c, 0)) then
            c = ieor(shiftr(c, 1), POLY)
         else
            c = shiftr(c, 1)
         endif
      enddo
      tab(n) = c
   enddo
   endsubroutine init_crc32_table

   pure function crc32_fast(tag, data, tab) result(crc)
   integer(I1P), intent(in) :: tag(4), data(:)
   integer(I8P), intent(in) :: tab(0:255)
   integer(I4P)             :: crc, i, idx
   integer(I8P)             :: c
   integer(I8P), parameter  :: MASK32 = 4294967295_I8P ! 0xFFFFFFFF

   c = MASK32
   do i = 1_I4P, 4_I4P
      idx = int(iand(ieor(c, iand(int(tag(i), I8P), 255_I8P)), 255_I8P), I4P)
      c = ieor(tab(idx), shiftr(c, 8))
   enddo
   do i = 1_I4P, size(data, kind=I4P)
      idx = int(iand(ieor(c, iand(int(data(i), I8P), 255_I8P)), 255_I8P), I4P)
      c = ieor(tab(idx), shiftr(c, 8))
   enddo
   c = ieor(c, MASK32)
   crc = int(c - merge(4294967296_I8P, 0_I8P, c > 2147483647_I8P), I4P)
   endfunction crc32_fast

   subroutine push_png_chunk(out, kind, data, tab)
   type(byte_buf_t), intent(inout) :: out
   character(len=4), intent(in)    :: kind
   integer(I1P),     intent(in)    :: data(:)
   integer(I8P),     intent(in)    :: tab(0:255)
   integer(I1P)                    :: tag(4)
   integer(I4P)                    :: k

   do k = 1_I4P, 4_I4P
      tag(k) = u8_byte(iachar(kind(k:k)))
   enddo
   call buf_push_bytes(out, be32(size(data, kind=I4P)))
   call buf_push_bytes(out, tag)
   if (size(data, kind=I4P) > 0_I4P) call buf_push_bytes(out, data)
   call buf_push_bytes(out, be32(crc32_fast(tag, data, tab)))
   endsubroutine push_png_chunk

   !--- Byte Buffer & Atomic Writer ------------------------------------------------------------------------------------

   subroutine buf_init(b, cap)
   type(byte_buf_t), intent(out) :: b
   integer(I4P),     intent(in)  :: cap

   b%n = 0_I4P ; b%cap = max(cap, 256_I4P)
   allocate(b%d(b%cap))
   endsubroutine buf_init

   subroutine buf_ensure(b, need)
   type(byte_buf_t), intent(inout) :: b
   integer(I4P),     intent(in)    :: need
   integer(I1P), allocatable       :: tmp(:)
   integer(I4P)                    :: ncap

   if (b%n + need <= b%cap) return
   ncap = max(b%cap * 2_I4P, b%n + need + 1024_I4P)
   allocate(tmp(ncap))
   if (b%n > 0_I4P) tmp(1:b%n) = b%d(1:b%n)
   call move_alloc(tmp, b%d)
   b%cap = ncap
   endsubroutine buf_ensure

   subroutine buf_push_u8(b, v)
   type(byte_buf_t), intent(inout) :: b
   integer(I4P),     intent(in)    :: v

   call buf_ensure(b, 1_I4P)
   b%n = b%n + 1_I4P
   b%d(b%n) = u8_byte(iand(v, 255_I4P))
   endsubroutine buf_push_u8

   subroutine buf_push_le16(b, v)
   type(byte_buf_t), intent(inout) :: b
   integer(I4P),     intent(in)    :: v

   call buf_ensure(b, 2_I4P)
   b%d(b%n + 1_I4P) = u8_byte(iand(v, 255_I4P))
   b%d(b%n + 2_I4P) = u8_byte(iand(shiftr(v, 8), 255_I4P))
   b%n = b%n + 2_I4P
   endsubroutine buf_push_le16

   subroutine buf_push_str(b, s)
   type(byte_buf_t), intent(inout) :: b
   character(len=*), intent(in)    :: s
   integer(I4P)                    :: i, m

   m = len(s, kind=I4P)
   call buf_ensure(b, m)
   do i = 1_I4P, m
      b%d(b%n + i) = u8_byte(iachar(s(i:i)))
   enddo
   b%n = b%n + m
   endsubroutine buf_push_str

   subroutine buf_push_bytes(b, arr)
   type(byte_buf_t), intent(inout) :: b
   integer(I1P),     intent(in)    :: arr(:)
   integer(I4P)                    :: m

   m = size(arr, kind=I4P)
   if (m < 1_I4P) return
   call buf_ensure(b, m)
   b%d(b%n + 1_I4P:b%n + m) = arr
   b%n = b%n + m
   endsubroutine buf_push_bytes

   pure function be16(v) result(bytes)
   integer(I4P), intent(in) :: v
   integer(I1P)             :: bytes(2)

   bytes(1) = u8_byte(iand(shiftr(v, 8), 255_I4P))
   bytes(2) = u8_byte(iand(v, 255_I4P))
   endfunction be16

   pure function be32(v) result(bytes)
   integer(I4P), intent(in) :: v
   integer(I1P)             :: bytes(4)
   integer(I8P)             :: u

   u = int(v, I8P)
   if (u < 0_I8P) u = u + 4294967296_I8P
   bytes(1) = u8_byte(int(shiftr(u, 24), I4P))
   bytes(2) = u8_byte(int(iand(shiftr(u, 16), 255_I8P), I4P))
   bytes(3) = u8_byte(int(iand(shiftr(u, 8), 255_I8P), I4P))
   bytes(4) = u8_byte(int(iand(u, 255_I8P), I4P))
   endfunction be32

   elemental function u8_byte(v) result(b)
   integer(I4P), intent(in) :: v
   integer(I1P)             :: b

   b = int(v - merge(256_I4P, 0_I4P, v > 127_I4P), I1P)
   endfunction u8_byte

   subroutine write_bytes_atomic(file, bytes, iostat, iomsg)
   character(len=*),              intent(in)  :: file
   integer(I1P),                  intent(in)  :: bytes(:)
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   character(len=:), allocatable              :: tmp
   character(len=512)                         :: msg
   integer(I4P)                               :: unit, ios

   iostat = 0_I4P ; iomsg = '' ; msg = ''
   tmp = temp_file_path(file)
   open(newunit=unit, file=tmp, access='stream', form='unformatted', action='write', status='replace', &
        iostat=ios, iomsg=msg)
   if (ios /= 0_I4P) then
      iostat = ios ; iomsg = trim(file)//': '//trim(msg) ; return
   endif
   write(unit, iostat=ios, iomsg=msg) bytes
   call publish_file(unit, tmp, file, ios, msg, bytes=int(size(bytes), I8P))
   if (ios /= 0_I4P) then
      iostat = ios ; iomsg = trim(msg)
   endif
   endsubroutine write_bytes_atomic

endmodule foresight_anim
