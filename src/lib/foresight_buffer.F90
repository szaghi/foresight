!< foresight_buffer, growable byte/text buffer with geometric doubling.
module foresight_buffer
!< foresight_buffer, growable byte/text buffer with geometric doubling.
!<
!< Backed by `integer(I1P), allocatable` rather than deferred-length `character` so nvfortran 26.9 never hits its
!< deferred-length component/move_alloc defects (bugs 22 and 34), and so large documents never assemble multi-megabyte
!< temporary strings on the stack (ifx 8 MB stack limit).
use penf, only : I1P, I4P

implicit none
private
public :: byte_buffer

type :: byte_buffer
   !< Growable byte/text buffer with geometric doubling.
   integer(I1P), allocatable :: data(:)      !< Backing storage (first `used` bytes are valid).
   integer(I4P)              :: used = 0_I4P !< Bytes currently stored.
   contains
      procedure, pass(self) :: clear           !< Reset byte count to zero, retaining capacity.
      procedure, pass(self) :: length          !< Current byte count.
      procedure, pass(self) :: reserve         !< Ensure capacity for `extra` additional bytes.
      procedure, pass(self) :: put             !< Append the bytes of a character string.
      procedure, pass(self) :: put_line        !< Append a character string followed by LF (`new_line('a')`).
      procedure, pass(self) :: put_bytes       !< Append raw bytes.
      procedure, pass(self) :: put_buffer      !< Append the contents of another `byte_buffer`.
      procedure, pass(self) :: to_string       !< Copy buffered bytes to a deferred-length character string.
      procedure, pass(self) :: write_formatted !< Write buffered bytes to a formatted stream unit in fixed chunks.
endtype byte_buffer

contains
   pure subroutine clear(self)
   !< Reset the buffered byte count to zero while keeping any allocated storage.
   class(byte_buffer), intent(inout) :: self !< Buffer.

   self%used = 0_I4P
   endsubroutine clear

   pure function length(self) result(n)
   !< Number of bytes currently stored in the buffer.
   class(byte_buffer), intent(in) :: self !< Buffer.
   integer(I4P)                   :: n    !< Byte count.

   n = self%used
   endfunction length

   pure subroutine reserve(self, extra)
   !< Ensure room for at least `extra` additional bytes, growing geometrically.
   class(byte_buffer), intent(inout) :: self     !< Buffer.
   integer(I4P),       intent(in)    :: extra    !< Additional bytes needed.
   integer(I1P), allocatable         :: grown(:) !< Larger backing array.
   integer(I4P)                      :: k        !< Byte index.
   integer(I4P)                      :: need     !< Required capacity.

   if (extra <= 0_I4P) return
   need = self%used + extra
   if (.not. allocated(self%data)) then
      allocate(self%data(max(256_I4P, 2_I4P * need)))
      self%used = 0_I4P
   elseif (need > size(self%data, kind=I4P)) then
      allocate(grown(max(2_I4P * size(self%data, kind=I4P), 2_I4P * need)))
      do k = 1_I4P, self%used
         grown(k) = self%data(k)
      enddo
      call move_alloc(grown, self%data)
   endif
   endsubroutine reserve

   pure subroutine put(self, text)
   !< Append the characters of `text` as raw bytes.
   class(byte_buffer), intent(inout) :: self !< Buffer.
   character(len=*),   intent(in)    :: text !< Text to append.
   integer(I4P)                      :: n    !< Character count.
   integer(I4P)                      :: k    !< Character index.
   integer(I4P)                      :: v    !< Unsigned byte value.

   n = len(text, kind=I4P)
   if (n == 0_I4P) return
   call self%reserve(n)
   do k = 1_I4P, n
      v = iachar(text(k:k), kind=I4P)
      if (v > 127_I4P) then
         self%data(self%used + k) = int(v - 256_I4P, I1P)
      else
         self%data(self%used + k) = int(v, I1P)
      endif
   enddo
   self%used = self%used + n
   endsubroutine put

   pure subroutine put_line(self, text)
   !< Append `text` followed by a line feed (`new_line('a')`).
   class(byte_buffer), intent(inout) :: self !< Buffer.
   character(len=*),   intent(in)    :: text !< Line text.

   call self%put(text)
   call self%reserve(1_I4P)
   self%used = self%used + 1_I4P
   self%data(self%used) = int(iachar(new_line('a'), kind=I4P), I1P)
   endsubroutine put_line

   pure subroutine put_bytes(self, bytes, count)
   !< Append `bytes` (or its first `count` elements when `count` is present).
   class(byte_buffer), intent(inout)        :: self     !< Buffer.
   integer(I1P),       intent(in)           :: bytes(:) !< Bytes to append.
   integer(I4P),       intent(in), optional :: count    !< Number of bytes to copy.
   integer(I4P)                             :: n        !< Byte count.
   integer(I4P)                             :: k        !< Byte index.

   n = size(bytes, kind=I4P)
   if (present(count)) n = min(n, max(0_I4P, count))
   if (n == 0_I4P) return
   call self%reserve(n)
   do k = 1_I4P, n
      self%data(self%used + k) = bytes(k)
   enddo
   self%used = self%used + n
   endsubroutine put_bytes

   pure subroutine put_buffer(self, other)
   !< Append the contents of `other`.
   class(byte_buffer), intent(inout) :: self  !< Destination buffer.
   type(byte_buffer),  intent(in)    :: other !< Source buffer.
   integer(I4P)                      :: k     !< Byte index.

   if (other%used <= 0_I4P) return
   call self%reserve(other%used)
   do k = 1_I4P, other%used
      self%data(self%used + k) = other%data(k)
   enddo
   self%used = self%used + other%used
   endsubroutine put_buffer

   pure function to_string(self) result(text)
   !< Copy buffered bytes into a deferred-length character string.
   class(byte_buffer), intent(in) :: self !< Buffer.
   character(len=:), allocatable  :: text !< Resulting string.
   integer(I4P)                   :: k    !< Byte index.

   if (self%used <= 0_I4P) then
      text = ''
      return
   endif
   allocate(character(len=self%used) :: text)
   do k = 1_I4P, self%used
      text(k:k) = achar(iand(int(self%data(k), I4P), 255_I4P))
   enddo
   endfunction to_string

   subroutine write_formatted(self, unit, iostat, iomsg)
   !< Write buffered bytes to formatted stream `unit` in fixed chunks without large stack temporaries.
   class(byte_buffer), intent(in)    :: self   !< Buffer.
   integer(I4P),       intent(in)    :: unit   !< Open formatted stream unit.
   integer(I4P),       intent(inout) :: iostat !< I/O status (no-op if already non-zero).
   character(len=*),   intent(inout) :: iomsg  !< I/O message.
   integer(I4P), parameter           :: CHUNK = 8192_I4P !< Chunk size [bytes].
   character(len=CHUNK)              :: slab   !< Fixed-size chunk buffer.
   integer(I4P)                      :: pos    !< Start byte index in buffer.
   integer(I4P)                      :: take   !< Bytes in current chunk.
   integer(I4P)                      :: k      !< Byte index within chunk.

   if (self%used <= 0_I4P .or. iostat /= 0_I4P) return
   pos = 1_I4P
   do while (pos <= self%used .and. iostat == 0_I4P)
      take = min(CHUNK, self%used - pos + 1_I4P)
      do k = 1_I4P, take
         slab(k:k) = achar(iand(int(self%data(pos + k - 1_I4P), I4P), 255_I4P))
      enddo
      write(unit, '(A)', advance='no', iostat=iostat, iomsg=iomsg) slab(1:take)
      pos = pos + take
   enddo
   endsubroutine write_formatted
endmodule foresight_buffer
