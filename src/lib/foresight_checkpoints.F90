!< foresight_checkpoints, XH5F and VTK checkpoint time-series discovery.
module foresight_checkpoints
!< foresight_checkpoints, XH5F and VTK checkpoint time-series discovery.
!<
!< Scans a directory for numbered XH5F (`-proc000000.h5` / `.h5`) or VTK (`.vti`/`.vtr`/`.vts`/`.vtm`/`.vtkhdf`)
!< checkpoint series via `list_directory`, sorted numerically by iteration with `start:end:stride`.
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite, ieee_quiet_nan, ieee_value
use foresight_mesh_xh5f, only : FILE_NAME_LEN
use foresight_sort, only : sorted
use foresight_sys, only : list_directory
use hdfor, only : hdf5_error, hdf5_file, is_hdf5
use penf, only : I4P, I8P, R8P

implicit none
private
public :: discover_checkpoints

contains
   subroutine discover_checkpoints(run_prefix, files, iterations, times, iostat, iomsg, step_start, step_end, step_stride)
   !< Scan `run_prefix`'s directory for XH5F or VTK checkpoints sorted numerically by iteration.
   character(len=*),                         intent(in)           :: run_prefix  !< Path prefix (e.g. `run/case`).
   character(len=FILE_NAME_LEN), allocatable, intent(out)         :: files(:)    !< Sorted checkpoint paths.
   integer(I8P),                 allocatable, intent(out)         :: iterations(:)!< Iteration of each checkpoint.
   real(R8P),                    allocatable, intent(out)         :: times(:)    !< Physical time of each checkpoint.
   integer(I4P),                             intent(out)          :: iostat      !< 0 on success.
   character(len=:),             allocatable, intent(out)         :: iomsg       !< Error diagnostic.
   integer(I8P),                             intent(in), optional :: step_start  !< Minimum iteration (inclusive).
   integer(I8P),                             intent(in), optional :: step_end    !< Maximum iteration (inclusive).
   integer(I4P),                             intent(in), optional :: step_stride !< Keep every `step_stride`-th match.
   character(len=:), allocatable                                  :: dir, base, names, entry, full
   character(len=FILE_NAME_LEN), allocatable                      :: raw_f(:)
   integer(I8P),                 allocatable                      :: raw_it(:)
   real(R8P),                    allocatable                      :: raw_t(:)
   integer(I4P),                 allocatable                      :: ord(:)
   integer(I4P)                                                   :: slash, p, q, nraw, nsel, k, stride, idx, j
   integer(I8P)                                                   :: it
   real(R8P)                                                      :: tv
   logical                                                        :: ok, dup

   iostat = 0_I4P
   iomsg = ''
   allocate(files(0), iterations(0), times(0))
   stride = 1_I4P
   if (present(step_stride)) stride = max(step_stride, 1_I4P)

   slash = max(index(trim(run_prefix), '/', back=.true., kind=I4P), index(trim(run_prefix), achar(92), back=.true., kind=I4P))
   if (slash > 0_I4P) then
      dir = run_prefix(1:slash - 1_I4P)
      base = trim(run_prefix(slash + 1_I4P:))
   else
      dir = '.'
      base = trim(run_prefix)
   endif
   if (len(base) == 0) then
      iostat = 1_I4P ; iomsg = 'batch: empty checkpoint run prefix' ; return
   endif

   call list_directory(dir, names, iostat)
   if (iostat /= 0_I4P) then
      iomsg = 'batch: cannot read directory "'//dir//'"' ; return
   endif

   allocate(raw_f(32), raw_it(32), raw_t(32))
   nraw = 0_I4P
   p = 1_I4P
   do while (p <= len(names))
      q = index(names(p:), achar(0))
      if (q <= 0_I4P) exit
      entry = names(p:p + q - 2_I4P)
      p = p + q
      call match_checkpoint_entry(entry, base, ok, it)
      if (.not. ok) cycle
      if (present(step_start)) then
         if (it < step_start) cycle
      endif
      if (present(step_end)) then
         if (it > step_end) cycle
      endif
      dup = .false.
      do j = 1_I4P, nraw
         if (raw_it(j) == it) then
            dup = .true.
            exit
         endif
      enddo
      if (dup) cycle
      if (dir == '.') then
         full = entry
      else
         full = dir//'/'//entry
      endif
      tv = probe_checkpoint_time(full, it)
      if (nraw >= size(raw_f, kind=I4P)) call grow_candidates(raw_f, raw_it, raw_t, nraw)
      nraw = nraw + 1_I4P
      raw_f(nraw) = full
      raw_it(nraw) = it
      raw_t(nraw) = tv
   enddo

   if (nraw == 0_I4P) then
      iostat = 1_I4P
      iomsg = 'batch: no checkpoints found matching "'//trim(run_prefix)//'"'
      return
   endif

   ord = sorted(real(raw_it(1:nraw), R8P))
   nsel = (nraw - 1_I4P) / stride + 1_I4P
   deallocate(files, iterations, times)
   allocate(files(nsel), iterations(nsel), times(nsel))
   j = 0_I4P
   do k = 1_I4P, nraw, stride
      j = j + 1_I4P
      idx = ord(k)
      files(j) = raw_f(idx)
      iterations(j) = raw_it(idx)
      times(j) = raw_t(idx)
   enddo
   endsubroutine discover_checkpoints

   pure subroutine match_checkpoint_entry(entry, base, matched, iter)
   !< Match `<base>[-_]<digits>(-proc000000.h5|.h5|.vti|.vtr|.vts|.vtm|.vtkhdf)`.
   character(len=*), intent(in)  :: entry
   character(len=*), intent(in)  :: base
   logical,          intent(out) :: matched
   integer(I8P),     intent(out) :: iter
   integer(I4P)                  :: lb, le, pos, d1, d2, ios
   character(len=:), allocatable :: tail, lo

   matched = .false.
   iter = 0_I8P
   lb = len(base)
   le = len_trim(entry)
   if (le <= lb + 3_I4P) return
   if (entry(1:lb) /= base) return
   pos = lb + 1_I4P
   if (entry(pos:pos) == '-' .or. entry(pos:pos) == '_') pos = pos + 1_I4P
   d1 = pos
   do while (pos <= le)
      if (entry(pos:pos) < '0' .or. entry(pos:pos) > '9') exit
      pos = pos + 1_I4P
   enddo
   d2 = pos - 1_I4P
   if (d2 < d1) return
   tail = entry(pos:le)
   lo = lower_ascii(tail)
   if (lo == '-proc000000.h5' .or. lo == '.h5' .or. lo == '.vti' .or. lo == '.vtr' .or. &
       lo == '.vts' .or. lo == '.vtm' .or. lo == '.vtkhdf') then
      read(entry(d1:d2), *, iostat=ios) iter
      matched = (ios == 0_I4P)
   endif
   endsubroutine match_checkpoint_entry

   function probe_checkpoint_time(path, iter) result(t)
   !< Read simulation time from XH5F v1 `/xh5f/time` or sibling `.xdmf` if present; otherwise `real(iter, R8P)`.
   character(len=*), intent(in) :: path
   integer(I8P),     intent(in) :: iter
   real(R8P)                    :: t
   type(hdf5_file)              :: h5
   type(hdf5_error)             :: err, cerr
   real(R8P)                    :: v
   integer(I4P)                 :: k
   character(len=:), allocatable :: xdmf, lo

   t = real(iter, R8P)
   lo = lower_ascii(trim(path))
   if (len(lo) >= 3) then
      if (lo(len(lo) - 2:) == '.h5') then
         if (is_hdf5(trim(path))) then
            call h5%open(trim(path), err)
            if (.not. err%failed()) then
               if (h5%has('/xh5f/time')) then
                  call h5%read('/xh5f/time', v, err)
                  if (.not. err%failed() .and. ieee_is_finite(v)) t = v
               endif
               call h5%close(cerr)
               if (t /= real(iter, R8P)) return
            endif
         endif
         k = index(trim(path), '-proc', back=.true.)
         if (k > 1_I4P) then
            xdmf = path(1:k - 1_I4P)//'.xdmf'
            v = read_xdmf_time(xdmf)
            if (ieee_is_finite(v)) t = v
         endif
      endif
   endif
   endfunction probe_checkpoint_time

   function read_xdmf_time(path) result(t)
   !< Extract `<Time Value="...">` from an XDMF file if present; returns NaN if unavailable.
   character(len=*), intent(in) :: path
   real(R8P)                    :: t
   character(len=512)           :: line
   integer(I4P)                 :: u, ios, k, q
   logical                      :: ex

   t = -huge(1.0_R8P)
   inquire(file=trim(path), exist=ex)
   if (.not. ex) return
   open(newunit=u, file=trim(path), status='old', action='read', iostat=ios)
   if (ios /= 0_I4P) return
   do
      read(u, '(A)', iostat=ios) line
      if (ios /= 0_I4P) exit
      k = index(line, '<Time Value="')
      if (k == 0_I4P) cycle
      k = k + len('<Time Value="')
      q = index(line(k:), '"')
      if (q > 1_I4P) read(line(k:k + q - 2_I4P), *, iostat=ios) t
      exit
   enddo
   close(u)
   if (t == -huge(1.0_R8P)) t = ieee_value(1.0_R8P, ieee_quiet_nan)
   endfunction read_xdmf_time

   subroutine grow_candidates(f, it, tv, n)
   character(len=FILE_NAME_LEN), allocatable, intent(inout) :: f(:)
   integer(I8P),                 allocatable, intent(inout) :: it(:)
   real(R8P),                    allocatable, intent(inout) :: tv(:)
   integer(I4P),                              intent(in)    :: n
   character(len=FILE_NAME_LEN), allocatable                :: nf(:)
   integer(I8P),                 allocatable                :: nit(:)
   real(R8P),                    allocatable                :: ntv(:)
   integer(I4P)                                             :: ncap

   ncap = max(2_I4P * n, 32_I4P)
   allocate(nf(ncap), nit(ncap), ntv(ncap))
   nf(1:n) = f(1:n) ; nit(1:n) = it(1:n) ; ntv(1:n) = tv(1:n)
   call move_alloc(nf, f) ; call move_alloc(nit, it) ; call move_alloc(ntv, tv)
   endsubroutine grow_candidates

   pure function lower_ascii(s) result(r)
   character(len=*), intent(in)  :: s
   character(len=:), allocatable :: r
   integer(I4P)                  :: i, n, c

   n = len(s)
   allocate(character(len=n) :: r)
   do i = 1_I4P, n
      c = iachar(s(i:i))
      if (c >= iachar('A') .and. c <= iachar('Z')) c = c + 32_I4P
      r(i:i) = achar(c)
   enddo
   endfunction lower_ascii
endmodule foresight_checkpoints
