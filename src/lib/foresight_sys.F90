!< foresight_sys, minimal libc interop for the services standard Fortran lacks.
module foresight_sys
!< foresight_sys, minimal libc interop for the services standard Fortran lacks.
!<
!< Standard Fortran has neither a file rename nor a sub-second sleep. Both are needed by the live (watch) mode: the
!< output page is rewritten into a temporary file and atomically renamed over the published one (the browser must
!< never read a half-written page), and data files are polled at a fixed cadence. Nor can it read the output of a
!< shell command (gnuplot's `system("command")`): `command_output` reads it through a pipe.
!< `publish_file` closes a file written under a temporary name and renames it over the published one, unless writing
!< it failed: the published one is then left as it was.
!<
!< @note `rename_file` replaces an existing destination: atomically on POSIX (`rename`); on Windows (`_WIN32`) by
!< `MoveFileExA(..., MOVEFILE_REPLACE_EXISTING)`, the C runtime's `rename` failing there when the destination exists.
!< `sleep_ms` uses `Sleep` on `_WIN32` and `nanosleep` on POSIX (LP64 ABI: `time_t` and `long` both 64 bit on Linux and
!< macOS x86_64/aarch64). `file_bytes` opens in binary mode (`rb`) and uses 64-bit `_fseeki64`/`_ftelli64` on `_WIN32`.
use, intrinsic :: iso_c_binding, only : c_associated, c_char, c_f_pointer, c_int, c_int32_t, c_int64_t, c_intptr_t, c_loc, &
                                        c_long, c_null_char, c_ptr, c_size_t
use foresight_buffer, only : byte_buffer
use penf, only : I4P, I8P

implicit none
private
public :: command_output
public :: file_bytes
public :: list_directory
public :: publish_file
public :: rename_file
public :: sleep_ms
public :: temp_file_path

#ifndef _WIN32
type, bind(C) :: timespec
   !< POSIX `struct timespec`.
   integer(c_long) :: tv_sec  = 0_c_long !< Seconds.
   integer(c_long) :: tv_nsec = 0_c_long !< Nanoseconds, in [0, 999999999].
endtype timespec
#endif

interface
#ifdef _WIN32
   function c_move_file_ex(old, new, flags) result(ok) bind(C, name='MoveFileExA')
   !< Win32 `BOOL MoveFileExA(LPCSTR old, LPCSTR new, DWORD flags)` (kernel32).
   import :: c_char, c_int
   character(kind=c_char), intent(in)        :: old(*) !< Old path, null-terminated.
   character(kind=c_char), intent(in)        :: new(*) !< New path, null-terminated.
   integer(c_int),         intent(in), value :: flags  !< MOVEFILE_* flags.
   integer(c_int)                            :: ok     !< Nonzero on success.
   endfunction c_move_file_ex

   subroutine c_sleep_win32(milliseconds) bind(C, name='Sleep')
   !< Win32 `void Sleep(DWORD dwMilliseconds)` (kernel32).
   import :: c_int32_t
   integer(c_int32_t), intent(in), value :: milliseconds !< Interval [ms].
   endsubroutine c_sleep_win32

   function c_getpid() result(pid) bind(C, name='GetCurrentProcessId')
   !< Win32 `DWORD GetCurrentProcessId(void)` (kernel32).
   import :: c_int32_t
   integer(c_int32_t) :: pid !< Process identifier.
   endfunction c_getpid

   function c_fseek64(stream, offset, whence) result(ierr) bind(C, name='_fseeki64')
   !< MSVCRT `int _fseeki64(FILE *stream, __int64 offset, int origin)`.
   import :: c_int, c_int64_t, c_ptr
   type(c_ptr),        intent(in), value :: stream !< Stream.
   integer(c_int64_t), intent(in), value :: offset !< Offset.
   integer(c_int),     intent(in), value :: whence !< From where.
   integer(c_int)                        :: ierr   !< 0 on success.
   endfunction c_fseek64

   function c_ftell64(stream) result(offset) bind(C, name='_ftelli64')
   !< MSVCRT `__int64 _ftelli64(FILE *stream)`.
   import :: c_int64_t, c_ptr
   type(c_ptr), intent(in), value :: stream !< Stream.
   integer(c_int64_t)             :: offset !< Position, -1 on error.
   endfunction c_ftell64

   function c_find_first_file(pattern, data) result(handle) bind(C, name='FindFirstFileA')
   !< Win32 `HANDLE FindFirstFileA(LPCSTR lpFileName, LPWIN32_FIND_DATAA lpFindFileData)`.
   import :: c_char, c_ptr
   character(kind=c_char), intent(in)  :: pattern(*) !< Search pattern, null-terminated.
   character(kind=c_char), intent(out) :: data(*)    !< WIN32_FIND_DATAA buffer (320 bytes).
   type(c_ptr)                         :: handle     !< Search handle, or INVALID_HANDLE_VALUE.
   endfunction c_find_first_file

   function c_find_next_file(handle, data) result(ok) bind(C, name='FindNextFileA')
   !< Win32 `BOOL FindNextFileA(HANDLE hFindFile, LPWIN32_FIND_DATAA lpFindFileData)`.
   import :: c_char, c_int, c_ptr
   type(c_ptr),            intent(in), value :: handle  !< Search handle.
   character(kind=c_char), intent(out)       :: data(*) !< WIN32_FIND_DATAA buffer.
   integer(c_int)                            :: ok      !< Nonzero while entries remain.
   endfunction c_find_next_file

   function c_find_close(handle) result(ok) bind(C, name='FindClose')
   !< Win32 `BOOL FindClose(HANDLE hFindFile)`.
   import :: c_int, c_ptr
   type(c_ptr), intent(in), value :: handle !< Search handle.
   integer(c_int)                 :: ok     !< Nonzero on success.
   endfunction c_find_close
#else
   function c_opendir(name) result(dir) bind(C, name='opendir')
   !< POSIX `DIR *opendir(const char *name)`.
   import :: c_char, c_ptr
   character(kind=c_char), intent(in) :: name(*) !< Directory path, null-terminated.
   type(c_ptr)                        :: dir     !< Directory stream, null on error.
   endfunction c_opendir

   function c_readdir(dir) result(ent) bind(C, name='readdir')
   !< POSIX `struct dirent *readdir(DIR *dirp)`.
   import :: c_ptr
   type(c_ptr), intent(in), value :: dir !< Directory stream.
   type(c_ptr)                    :: ent !< Next entry, null at end or error.
   endfunction c_readdir

   function c_closedir(dir) result(ierr) bind(C, name='closedir')
   !< POSIX `int closedir(DIR *dirp)`.
   import :: c_int, c_ptr
   type(c_ptr), intent(in), value :: dir  !< Directory stream.
   integer(c_int)                 :: ierr !< 0 on success.
   endfunction c_closedir
   function c_nanosleep(req, rem) result(ierr) bind(C, name='nanosleep')
   !< C `int nanosleep(const struct timespec *req, struct timespec *rem)`.
   import :: c_int, timespec
   type(timespec), intent(in)  :: req  !< Requested interval.
   type(timespec), intent(out) :: rem  !< Remaining interval if interrupted.
   integer(c_int)              :: ierr !< 0 on success, -1 on error or interruption.
   endfunction c_nanosleep

   function c_getpid() result(pid) bind(C, name='getpid')
   !< POSIX `pid_t getpid(void)`.
   import :: c_int
   integer(c_int) :: pid !< Process identifier.
   endfunction c_getpid

   function c_fseek(stream, offset, whence) result(ierr) bind(C, name='fseek')
   !< C `int fseek(FILE *stream, long offset, int whence)`.
   import :: c_int, c_long, c_ptr
   type(c_ptr),     intent(in), value :: stream !< Stream.
   integer(c_long), intent(in), value :: offset !< Offset.
   integer(c_int),  intent(in), value :: whence !< From where.
   integer(c_int)                     :: ierr   !< 0 on success.
   endfunction c_fseek

   function c_ftell(stream) result(offset) bind(C, name='ftell')
   !< C `long ftell(FILE *stream)`.
   import :: c_long, c_ptr
   type(c_ptr), intent(in), value :: stream !< Stream.
   integer(c_long)                :: offset !< Position, -1 on error.
   endfunction c_ftell
#endif

   function c_rename(old, new) result(ierr) bind(C, name='rename')
   !< C `int rename(const char *old, const char *new)`.
   import :: c_char, c_int
   character(kind=c_char), intent(in) :: old(*) !< Old path, null-terminated.
   character(kind=c_char), intent(in) :: new(*) !< New path, null-terminated.
   integer(c_int)                     :: ierr   !< 0 on success, -1 on error.
   endfunction c_rename

   function c_fopen(path, mode) result(stream) bind(C, name='fopen')
   !< C `FILE *fopen(const char *path, const char *mode)`.
   import :: c_char, c_ptr
   character(kind=c_char), intent(in) :: path(*) !< Path, null-terminated.
   character(kind=c_char), intent(in) :: mode(*) !< Mode, null-terminated.
   type(c_ptr)                        :: stream  !< Stream, null on error.
   endfunction c_fopen

   function c_fclose(stream) result(ierr) bind(C, name='fclose')
   !< C `int fclose(FILE *stream)`.
   import :: c_int, c_ptr
   type(c_ptr), intent(in), value :: stream !< Stream.
   integer(c_int)                 :: ierr   !< 0 on success.
   endfunction c_fclose

   function c_remove(path) result(ierr) bind(C, name='remove')
   !< C `int remove(const char *path)`.
   import :: c_char, c_int
   character(kind=c_char), intent(in) :: path(*) !< Path, null-terminated.
   integer(c_int)                     :: ierr    !< 0 on success, -1 on error.
   endfunction c_remove

   function c_popen(command, mode) result(stream) bind(C, name='popen')
   !< C `FILE *popen(const char *command, const char *mode)`.
   import :: c_char, c_ptr
   character(kind=c_char), intent(in) :: command(*) !< Shell command, null-terminated.
   character(kind=c_char), intent(in) :: mode(*)    !< `r`, null-terminated.
   type(c_ptr)                        :: stream     !< Pipe, null on error.
   endfunction c_popen

   function c_fread(buffer, size, count, stream) result(items) bind(C, name='fread')
   !< C `size_t fread(void *ptr, size_t size, size_t nmemb, FILE *stream)`.
   import :: c_char, c_ptr, c_size_t
   character(kind=c_char), intent(out)       :: buffer(*) !< Bytes read.
   integer(c_size_t),      intent(in), value :: size      !< Item size.
   integer(c_size_t),      intent(in), value :: count     !< Items wanted.
   type(c_ptr),            intent(in), value :: stream    !< Stream.
   integer(c_size_t)                         :: items     !< Items read.
   endfunction c_fread

   function c_pclose(stream) result(status) bind(C, name='pclose')
   !< C `int pclose(FILE *stream)`.
   import :: c_int, c_ptr
   type(c_ptr), intent(in), value :: stream !< Pipe.
   integer(c_int)                 :: status !< Wait status of the command, -1 on error.
   endfunction c_pclose
endinterface

contains
   function temp_file_path(file, tag) result(tmp)
   !< A temporary file path beside `file` (`<file>.tmp.<pid>.<salt>`), unique across concurrent processes and threads
   !< (stateless: mixes the process id, high-resolution clock, stack address, and an optional caller `tag`).
   character(len=*), intent(in)           :: file  !< Final destination path.
   integer(I4P),     intent(in), optional :: tag   !< Optional caller salt.
   character(len=:), allocatable          :: tmp   !< Temporary path.
   integer(I4P), target                   :: local !< Stack address distinguishes concurrent threads without shared state.
   integer(I8P)                           :: pid   !< Process id.
   integer(I8P)                           :: tick  !< Clock tick.
   integer(I8P)                           :: addr  !< Stack address bits.
   integer(I8P)                           :: salt  !< Mixed salt.
   character(len=48)                      :: suffix !< Formatted suffix.

   local = 0_I4P
   if (present(tag)) local = tag
   pid = int(c_getpid(), I8P)
   call system_clock(tick)
   addr = int(transfer(c_loc(local), 0_c_intptr_t), I8P)
   salt = ieor(ieor(tick, ishft(addr, -3)), int(local, I8P) * 2654435761_I8P)
   salt = iand(salt, int(z'7fffffff', I8P))
   write(suffix, '(".tmp.",I0,".",Z8.8)') pid, int(salt, I4P)
   tmp = trim(file)//trim(suffix)
   endfunction temp_file_path

   subroutine command_output(command, output, status)
   !< Run the shell `command` (`/bin/sh -c`) and read its standard output, as gnuplot's `system("command")`.
   !<
   !< `status` is the command's exit status (0 on success), -1 if it could not run.
   character(len=*),              intent(in)  :: command !< Shell command.
   character(len=:), allocatable, intent(out) :: output  !< Its standard output.
   integer(I4P),                  intent(out) :: status  !< Exit status, -1 if it did not run.
   integer(c_size_t), parameter               :: CHUNK = 4096_c_size_t !< Bytes read at once.
   character(kind=c_char)                     :: buffer(CHUNK) !< Bytes read.
   type(byte_buffer)                          :: acc     !< Accumulated output.
   type(c_ptr)                                :: stream  !< Pipe.
   integer(c_size_t)                          :: n       !< Bytes read.
   integer(c_int)                             :: code    !< Wait status.
   integer(I4P)                               :: k       !< Byte counter.

   output = ''
   status = -1_I4P
   stream = c_popen(command//c_null_char, 'r'//c_null_char)
   if (.not. c_associated(stream)) return
   do
      n = c_fread(buffer, 1_c_size_t, CHUNK, stream)
      if (n <= 0_c_size_t) exit
      block
         character(len=int(n, I4P)) :: piece !< Bytes as text.

         do k = 1_I4P, int(n, I4P)
            piece(k:k) = buffer(k)
         enddo
         call acc%put(piece)
      endblock
   enddo
   output = acc%to_string()
   code = c_pclose(stream)
   if (code == -1_c_int) return
   ! the exit status of a normal exit (WEXITSTATUS), else (a signal) the wait status
   if (iand(code, 127_c_int) == 0_c_int) then
      status = int(iand(ishft(code, -8), 255_c_int), I4P)
   else
      status = int(code, I4P)
   endif
   endsubroutine command_output

   subroutine list_directory(path, entries, iostat)
   !< List the entry names of directory `path` (excluding `.` and `..`) without invoking a shell, returning them in
   !< `entries` terminated by `achar(0)` each. `iostat` is 0 on success and non-zero if `path` cannot be opened.
   character(len=*),              intent(in)  :: path    !< Directory path (empty means `.`).
   character(len=:), allocatable, intent(out) :: entries !< NUL-terminated entry names.
   integer(I4P),                  intent(out) :: iostat  !< 0 on success, 1 on failure.
   character(len=:), allocatable              :: folder  !< Cleaned path.
   type(byte_buffer)                          :: acc     !< Accumulated entry names.
#ifdef _WIN32
   integer(I4P), parameter                    :: NAME_START = 45_I4P !< 1-based offset of cFileName in WIN32_FIND_DATAA.
   integer(I4P), parameter                    :: MAX_NAME = 260_I4P  !< MAX_PATH.
   character(kind=c_char)                     :: fdata(320)          !< WIN32_FIND_DATAA buffer.
   type(c_ptr)                                :: handle              !< Search handle.
   character(len=:), allocatable              :: pattern             !< `<folder>\*`.
   integer(c_int)                             :: ok                  !< FindNextFileA/FindClose status.
   integer(I4P)                               :: k, n                !< Counters.
#else
#ifdef __APPLE__
   integer(I4P), parameter                    :: NAME_START = 22_I4P !< 1-based offset of d_name on macOS dirent.
   integer(I4P), parameter                    :: MAX_NAME = 1024_I4P !< Max entry name length.
#else
   integer(I4P), parameter                    :: NAME_START = 20_I4P !< 1-based offset of d_name on Linux LP64 dirent.
   integer(I4P), parameter                    :: MAX_NAME = 256_I4P  !< Max entry name length.
#endif
   type(c_ptr)                                :: dir                 !< Directory stream.
   type(c_ptr)                                :: ent                 !< Current dirent pointer.
   character(kind=c_char), pointer            :: raw(:)              !< Raw dirent bytes.
   integer(c_int)                             :: ierr                !< closedir status.
   integer(I4P)                               :: k, n                !< Counters.
#endif

   entries = ''
   iostat = 1_I4P
   folder = trim(path)
   if (len(folder) == 0) folder = '.'
#ifdef _WIN32
   if (folder(len(folder):len(folder)) == '/' .or. folder(len(folder):len(folder)) == '\') then
      pattern = folder//'*'
   else
      pattern = folder//'\*'
   endif
   handle = c_find_first_file(pattern//c_null_char, fdata)
   if (.not. c_associated(handle) .or. transfer(handle, 0_c_intptr_t) == -1_c_intptr_t) return
   iostat = 0_I4P
   do
      n = 0_I4P
      do k = 1_I4P, MAX_NAME
         if (fdata(NAME_START + k - 1_I4P) == c_null_char) exit
         n = k
      enddo
      if (n > 0_I4P) then
         block
            character(len=n) :: name !< Entry name.
            do k = 1_I4P, n
               name(k:k) = fdata(NAME_START + k - 1_I4P)
            enddo
            if (name /= '.' .and. name /= '..') call acc%put(name//achar(0))
         endblock
      endif
      ok = c_find_next_file(handle, fdata)
      if (ok == 0_c_int) exit
   enddo
   ok = c_find_close(handle)
#else
   dir = c_opendir(folder//c_null_char)
   if (.not. c_associated(dir)) return
   iostat = 0_I4P
   do
      ent = c_readdir(dir)
      if (.not. c_associated(ent)) exit
      call c_f_pointer(ent, raw, [NAME_START + MAX_NAME])
      n = 0_I4P
      do k = 1_I4P, MAX_NAME
         if (raw(NAME_START + k - 1_I4P) == c_null_char) exit
         n = k
      enddo
      if (n > 0_I4P) then
         block
            character(len=n) :: name !< Entry name.
            do k = 1_I4P, n
               name(k:k) = raw(NAME_START + k - 1_I4P)
            enddo
            if (name /= '.' .and. name /= '..') call acc%put(name//achar(0))
         endblock
      endif
   enddo
   ierr = c_closedir(dir)
#endif
   entries = acc%to_string()
   endsubroutine list_directory

   subroutine publish_file(unit, tmp, file, iostat, iomsg, bytes)
   !< Close `unit`, connected to `tmp`, and rename `tmp` over `file`; if the writes failed (`iostat` not 0 on entry) or
   !< are found short now, delete `tmp` and leave `file` as it was.
   !<
   !< The size of `tmp` is compared with the bytes written: gfortran 16 reports neither a `write`, a `flush` nor a
   !< `close` losing data on a full disk (all return 0), nvfortran 26.9 does. A file longer than `bytes` is not short
   !< (record ends of two characters).
   integer(I4P),     intent(in)           :: unit   !< Unit, a stream one when `bytes` is absent.
   character(len=*), intent(in)           :: tmp    !< File written.
   character(len=*), intent(in)           :: file   !< File to publish.
   integer(I4P),     intent(inout)        :: iostat !< Status of the writes on entry, of the publication on exit.
   character(len=*), intent(inout)        :: iomsg  !< Its message.
   integer(I8P),     intent(in), optional :: bytes  !< Bytes written; the stream's position when absent.
   integer(I8P)                           :: wanted !< Bytes written.
   integer(I8P)                           :: found  !< Bytes in the file.
   integer(I4P)                           :: status !< I/O status.
   integer(c_int)                         :: ierr   !< C return code.

   wanted = 0_I8P
   if (present(bytes)) then
      wanted = bytes
   else
      inquire(unit=unit, pos=wanted, iostat=status)
      if (status /= 0_I4P) wanted = 1_I8P
      wanted = wanted - 1_I8P
   endif
   if (iostat == 0_I4P) flush(unit, iostat=iostat, iomsg=iomsg)
   if (iostat == 0_I4P) then
      ! by the system: gfortran's inquire answers with the unit's own count while the file is connected
      found = file_bytes(tmp)
      if (found < wanted) then
         iostat = 1_I4P
         iomsg = 'cannot write "'//tmp//'": the file is shorter than what was written (disk full?)'
      endif
   endif
   if (iostat == 0_I4P) then
      close(unit, iostat=status)
      if (status /= 0_I4P) then
         iostat = status
         iomsg = 'cannot close "'//tmp//'"'
      else
         call rename_file(tmp, file, iostat=iostat)
         if (iostat == 0_I4P) return
         iostat = 1_I4P
         iomsg = 'cannot rename "'//tmp//'" to "'//file//'"'
      endif
      call drop
   else
      ! emptied before it is closed: the close writes what is buffered, and where it cannot both gfortran and nvfortran
      ! keep the file open, its space and its descriptor lost (closed again, nvfortran frees its stream twice); and
      ! emptied after it, for its space where even a buffer does not fit (gfortran then loses the descriptor)
      call drop
      close(unit, iostat=status)
      call drop
   endif
   ierr = c_remove(tmp//c_null_char)
   contains
      subroutine drop
      !< Empty the temporary file, by its name.
      type(c_ptr) :: stream !< The file.

      stream = c_fopen(tmp//c_null_char, 'wb'//c_null_char)
      if (c_associated(stream)) ierr = c_fclose(stream)
      endsubroutine drop
   endsubroutine publish_file

   function file_bytes(file) result(bytes)
   !< Size of `file` by the system in binary mode, whatever a Fortran unit connected to it believes; -1 on error.
   character(len=*), intent(in) :: file   !< File.
   integer(I8P)                 :: bytes  !< Size.
   integer(c_int), parameter    :: SEEK_END = 2_c_int !< POSIX/ANSI C.
   type(c_ptr)                  :: stream !< Stream.
   integer(c_int)               :: ierr   !< C return code.

   bytes = -1_I8P
   stream = c_fopen(trim(file)//c_null_char, 'rb'//c_null_char)
   if (.not. c_associated(stream)) return
#ifdef _WIN32
   if (c_fseek64(stream, 0_c_int64_t, SEEK_END) == 0_c_int) bytes = int(c_ftell64(stream), I8P)
#else
   if (c_fseek(stream, 0_c_long, SEEK_END) == 0_c_int) bytes = int(c_ftell(stream), I8P)
#endif
   ierr = c_fclose(stream)
   endfunction file_bytes

   subroutine rename_file(old, new, iostat)
   !< Rename (move) file `old` to `new`, replacing `new` if it exists.
   !<
   !< On POSIX the replacement is atomic: a concurrent reader sees either the old or the new `new`, never a partial file;
   !< both paths must be on the same filesystem. On Windows (`_WIN32`) `MoveFileExA` replaces `new` (not atomically
   !< for a reader that has it open, which then makes the move fail).
   character(len=*), intent(in)            :: old    !< Current path.
   character(len=*), intent(in)            :: new    !< Target path.
   integer(I4P),     intent(out), optional :: iostat !< 0 on success, non-zero on failure; if absent, failure stops.
   integer(c_int)                          :: ierr   !< C return code.
#ifdef _WIN32
   integer(c_int), parameter               :: MOVEFILE_REPLACE_EXISTING = 1_c_int !< Replace an existing `new`.
   integer(c_int), parameter               :: MOVEFILE_COPY_ALLOWED = 2_c_int     !< Across volumes: copy, then delete.

   ierr = 0_c_int ! (the C runtime's rename fails on Windows when `new` exists)
   if (c_move_file_ex(trim(old)//c_null_char, trim(new)//c_null_char, &
                      ior(MOVEFILE_REPLACE_EXISTING, MOVEFILE_COPY_ALLOWED)) == 0_c_int) ierr = -1_c_int
#else
   ierr = c_rename(trim(old)//c_null_char, trim(new)//c_null_char)
#endif
   if (present(iostat)) then
      iostat = int(ierr, I4P)
   elseif (ierr /= 0_c_int) then
      error stop 'foresight_sys: rename_file failed: "'//trim(old)//'" -> "'//trim(new)//'"'
   endif
   endsubroutine rename_file

   subroutine sleep_ms(milliseconds)
   !< Suspend the calling thread for at least `milliseconds` ms.
   !<
   !< An interruption by a signal (`EINTR`) resumes the sleep for the remaining interval; any other `nanosleep` failure
   !< leaves `rem` untouched and returns instead of spinning.
   integer(I8P), intent(in) :: milliseconds !< Interval to sleep [ms]; non-positive values return immediately.
#ifdef _WIN32
   integer(I8P), parameter  :: MAX_CHUNK = int(huge(0_c_int32_t), I8P) !< Max Sleep chunk.
   integer(I8P)             :: left         !< Remaining milliseconds.
   integer(I8P)             :: chunk        !< Current chunk.

   if (milliseconds <= 0_I8P) return
   left = milliseconds
   do while (left > 0_I8P)
      chunk = min(left, MAX_CHUNK)
      call c_sleep_win32(int(chunk, c_int32_t))
      left = left - chunk
   enddo
#else
   integer(c_long), parameter :: NSEC_PER_SEC = 1000000000_c_long !< Nanoseconds per second.
   type(timespec)             :: req          !< Requested interval.
   type(timespec)             :: rem          !< Remaining interval after an interruption.

   if (milliseconds <= 0_I8P) return
   req%tv_sec  = int(milliseconds / 1000_I8P, c_long)
   req%tv_nsec = int(mod(milliseconds, 1000_I8P) * 1000000_I8P, c_long)
   do
      ! sentinel detects non-EINTR errors where POSIX leaves `rem` unmodified
      rem%tv_sec  = -1_c_long
      rem%tv_nsec = -1_c_long
      if (c_nanosleep(req, rem) == 0_c_int) exit
      if (rem%tv_sec < 0_c_long .or. rem%tv_nsec < 0_c_long .or. rem%tv_nsec >= NSEC_PER_SEC) exit
      if (rem%tv_sec == 0_c_long .and. rem%tv_nsec == 0_c_long) exit
      req = rem
   enddo
#endif
   endsubroutine sleep_ms
endmodule foresight_sys
