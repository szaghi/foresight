!< foresight_script_loops, parsing, expression-source, sharpening, filledcurves and voxel-grid helpers for scripts.
module foresight_script_loops
!< foresight_script_loops, standalone script parsing, `every` specification, expression-range scanning,
!< Savitzky-Golay `sharpened` filter, filledcurves option parsing, and voxel-grid helpers extracted from
!< `foresight_script_util` to keep every library module strictly under 3,500 LOC.
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite, ieee_is_nan
use foresight_axes, only : axes_names
use foresight_expression, only : expression_host, expression_object, symbols_object
use foresight_format, only : real_from_decimal
use foresight_script_state
use foresight_tokens, only : token_object, TOKEN_COMMA, TOKEN_RANGE, TOKEN_STRING, TOKEN_WORD, UNAME_CHARS
use penf, only : I4P, R8P

implicit none
private
public :: above_below_base
public :: expression_end
public :: expression_source
public :: filled_options
public :: first_columns
public :: parse_every
public :: plain_columns
public :: read_whole
public :: sharpened
public :: split_top
public :: sum_head
public :: to_number
public :: valid_axes
public :: vgrid_index
public :: vgrid_ranges
public :: voxel_word

contains
   subroutine parse_every(spec, every, iostat, iomsg, symbols, host)
   !< gnuplot `every point_incr:block_incr:start_point:start_block:end_point:end_block`; empty or missing fields keep
   !< their defaults (1, 1, 0, 0, no end, no end); with `symbols` a field may be an expression, `every ::j:0:j:0`.
   character(len=*),              intent(in)           :: spec     !< Specification.
   integer(I4P),                  intent(out)          :: every(6) !< Fields, ends -1 for none.
   integer(I4P),                  intent(out)          :: iostat   !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg    !< Error message.
   type(symbols_object),          intent(in), optional :: symbols  !< User variables and functions.
   class(expression_host),        intent(inout), optional :: host  !< Interpreter running expressions.
   integer(I4P)                                        :: start, colon, f
   logical                                             :: ok
   real(R8P)                                           :: v

   iostat = 0_I4P ; iomsg = ''
   every = [1_I4P, 1_I4P, 0_I4P, 0_I4P, -1_I4P, -1_I4P]
   ok = verify(spec, '0123456789:') == 0
   if (.not. ok .and. present(symbols)) then
      ok = .true. ; start = 1_I4P ; f = 0_I4P
      do while (ok .and. start <= len(spec) + 1)
         f = f + 1_I4P
         colon = index(spec(start:), ':', kind=I4P)
         if (colon == 0_I4P) then
            colon = len(spec, kind=I4P) + 1_I4P
         else
            colon = start + colon - 1_I4P
         endif
         ok = f <= 6_I4P
         if (ok .and. len_trim(spec(start:colon - 1_I4P)) > 0) then
            call symbols%constant(spec(start:colon - 1_I4P), v, iostat, iomsg, host=host)
            if (iostat /= 0_I4P) then
               iomsg = 'plot: every: '//iomsg
               return
            endif
            ok = v >= 0.0_R8P .and. v < 1.0e9_R8P
            if (ok) every(f) = int(v, I4P)
         endif
         start = colon + 1_I4P
      enddo
      if (ok) ok = every(1) > 0_I4P .and. every(2) > 0_I4P
      if (.not. ok) call fail('plot: every needs up to 6 non-negative integers separated by ":", positive increments '// &
                              '(point_incr:block_incr:start_point:start_block:end_point:end_block), not "'//spec//'"', &
                              iostat, iomsg)
      return
   endif
   start = 1_I4P ; f = 0_I4P
   do while (ok .and. start <= len(spec) + 1)
      f = f + 1_I4P
      colon = index(spec(start:), ':', kind=I4P)
      if (colon == 0_I4P) then
         colon = len(spec, kind=I4P) + 1_I4P
      else
         colon = start + colon - 1_I4P
      endif
      ok = f <= 6_I4P .and. colon - start < 10_I4P
      if (ok .and. colon > start) read(spec(start:colon - 1_I4P), *) every(f)
      start = colon + 1_I4P
   enddo
   if (ok) ok = every(1) > 0_I4P .and. every(2) > 0_I4P
   if (.not. ok) call fail('plot: every needs up to 6 non-negative integers separated by ":", positive increments '// &
                           '(point_incr:block_incr:start_point:start_block:end_point:end_block), not "'//spec//'"', &
                           iostat, iomsg)
   endsubroutine parse_every

   pure function first_columns(n) result(columns)
   !< The columns 1 to `n`.
   integer(I4P), intent(in) :: n
   integer(I4P)             :: columns(n)
   integer(I4P)             :: k

   columns = [(k, k = 1_I4P, n)]
   endfunction first_columns

   pure function plain_columns(columns) result(fields)
   !< `using` fields of plain columns.
   integer(I4P), intent(in) :: columns(:)
   type(expression_object)  :: fields(size(columns))
   integer(I4P)             :: f

   do f = 1_I4P, size(columns, kind=I4P)
      call fields(f)%set_column(columns(f))
   enddo
   endfunction plain_columns

   pure function sum_head(token) result(yes)
   !< Whether `token` ends with gnuplot's `sum`, its range next: `sum [i=1:n] term`.
   type(token_object), intent(in) :: token
   logical                        :: yes
   integer(I4P)                   :: n

   yes = .false.
   if (token%kind /= TOKEN_WORD) return
   n = len(token%text, kind=I4P)
   if (n < 3_I4P) return
   if (token%text(n - 2_I4P:n) /= 'sum') return
   yes = n == 3_I4P
   if (.not. yes) yes = scan(token%text(n - 3_I4P:n - 3_I4P), UNAME_CHARS//'$') == 0
   endfunction sum_head

   function expression_end(tokens, first) result(last)
   !< Last token of the expression starting at token `first`.
   type(token_object), intent(in) :: tokens(:)
   integer(I4P),       intent(in) :: first
   integer(I4P)                   :: last

   last = first
   do while (last < size(tokens, kind=I4P))
      if (.not. joined(tokens(last), tokens(last + 1_I4P))) exit
      last = last + 1_I4P
   enddo
   contains
      pure function joined(a, b) result(yes)
      type(token_object), intent(in) :: a, b
      logical                        :: yes
      character(len=*), parameter    :: OPERATORS = '.+-*/%?:<>=!&|^~'

      yes = .false.
      if (a%kind == TOKEN_COMMA .or. b%kind == TOKEN_COMMA) return
      if (b%kind == TOKEN_RANGE) then
         yes = b%first == a%last + 1_I4P
         return
      endif
      if (a%kind == TOKEN_WORD .and. len(a%text) > 0) then
         yes = scan(a%text(len(a%text):len(a%text)), OPERATORS) > 0 .or. a%text == 'eq' .or. a%text == 'ne'
         if (yes .and. a%text(len(a%text):len(a%text)) == '.' .and. len(a%text) > 1) then
            if (verify(a%text, '0123456789.') == 0) yes = .false.
         endif
      endif
      if (b%kind == TOKEN_WORD .and. len(b%text) > 0 .and. .not. yes) then
         yes = scan(b%text(1:1), OPERATORS) > 0 .or. b%text == 'eq' .or. b%text == 'ne'
      endif
      endfunction joined
   endfunction expression_end

   pure function expression_source(tokens) result(source)
   !< Expression text of `tokens`: quoted strings quoted again, ranges bracketed.
   type(token_object), intent(in) :: tokens(:)
   character(len=:), allocatable  :: source
   integer(I4P)                   :: k, c

   source = ''
   do k = 1_I4P, size(tokens, kind=I4P)
      select case (tokens(k)%kind)
      case (TOKEN_STRING)
         if (tokens(k)%quote == "'") then
            source = source//" '"//tokens(k)%text//"'"
         else
            source = source//' "'
            do c = 1_I4P, len(tokens(k)%text, kind=I4P)
               select case (tokens(k)%text(c:c))
               case ('"', '\')
                  source = source//'\'//tokens(k)%text(c:c)
               case (achar(9))
                  source = source//'\t'
               case default
                  source = source//tokens(k)%text(c:c)
               endselect
            enddo
            source = source//'"'
         endif
      case (TOKEN_RANGE)
         source = source//'['//tokens(k)%text//']'
      case default
         source = source//' '//tokens(k)%text
      endselect
   enddo
   source = trim(adjustl(source))
   endfunction expression_source

   pure function valid_axes(names) result(ok)
   !< Whether `names` concatenates supported axis names: x, y, y2, cb, x2.
   character(len=*), intent(in)  :: names
   logical                       :: ok
   character(len=:), allocatable :: bad
   logical                       :: named(5)

   named = .false.
   call axes_names(names, named(1), named(2), named(3), bad, cb=named(4), x2=named(5))
   ok = len(names) > 0 .and. len(bad) == 0
   endfunction valid_axes

   subroutine sharpened(func, x, y, sx, sy, host)
   !< gnuplot 6.0's sharpen filter: golden-section extrema refinement guided by 5-term Savitzky-Golay f''.
   type(expression_object), intent(inout)            :: func
   real(R8P),               intent(in)               :: x(:), y(:)
   real(R8P), allocatable,  intent(out)              :: sx(:), sy(:)
   class(expression_host),  intent(inout), optional  :: host
   real(R8P), parameter                              :: BIG = 1.0e300_R8P
   real(R8P), allocatable                            :: p(:)
   logical,   allocatable                            :: undefined(:)
   real(R8P)                                         :: hx, hy, t
   integer(I4P)                                      :: n, i, k, pass

   sx = x ; sy = y
   n = size(x, kind=I4P)
   if (n < 9_I4P) return
   p = y
   allocate(undefined(n))
   undefined = .not. ieee_is_finite(y)
   do i = 1_I4P, n
      if (ieee_is_nan(y(i))) then
         p(i) = 0.0_R8P
      elseif (.not. ieee_is_finite(y(i))) then
         p(i) = sign(BIG, y(i))
         undefined(i) = .false.
      endif
   enddo
   do pass = 1_I4P, 2_I4P
      do i = 5_I4P, n - 4_I4P
         if (pass == 1_I4P) then
            if (.not. (fpp(i - 2_I4P) < 0.0_R8P .or. fpp(i + 2_I4P) < 0.0_R8P)) cycle
            if (.not. (p(i) <= p(i - 1_I4P) .and. p(i) <= p(i + 1_I4P) .and. p(i) <= p(i - 2_I4P) .and. &
                       p(i) <= p(i + 2_I4P))) cycle
         else
            if (any(undefined(i - 1_I4P:i + 1_I4P))) cycle
            if (.not. (fpp(i - 2_I4P) > 0.0_R8P .or. fpp(i + 2_I4P) > 0.0_R8P)) cycle
            if (.not. (p(i) >= p(i - 1_I4P) .and. p(i) >= p(i + 1_I4P) .and. p(i) >= p(i - 2_I4P) .and. &
                       p(i) >= p(i + 2_I4P))) cycle
         endif
         hx = x(i) ; hy = p(i)
         call golden(pass == 2_I4P, x(i - 1_I4P), x(i + 1_I4P), hx, hy, host)
         sx = [sx, hx] ; sy = [sy, hy]
      enddo
   enddo
   do i = 2_I4P, size(sx, kind=I4P)
      k = i
      do while (k > 1_I4P)
         if (sx(k - 1_I4P) <= sx(k)) exit
         t = sx(k) ; sx(k) = sx(k - 1_I4P) ; sx(k - 1_I4P) = t
         t = sy(k) ; sy(k) = sy(k - 1_I4P) ; sy(k - 1_I4P) = t
         k = k - 1_I4P
      enddo
   enddo
   contains
      function fpp(c) result(d)
      integer(I4P), intent(in) :: c
      real(R8P)                :: d

      d = 0.0_R8P
      if (undefined(c)) return
      d = (2.0_R8P * p(c - 2_I4P) - p(c - 1_I4P) - 2.0_R8P * p(c) - p(c + 1_I4P) + 2.0_R8P * p(c + 2_I4P)) / 7.0_R8P
      endfunction fpp

      subroutine golden(maximize, xlow, xhigh, xhit, yhit, host)
      logical,                intent(in)              :: maximize
      real(R8P),              intent(in)              :: xlow, xhigh
      real(R8P),              intent(inout)           :: xhit, yhit
      class(expression_host), intent(inout), optional :: host
      real(R8P), parameter                            :: PHIM1 = 0.618034_R8P
      real(R8P), parameter                            :: EPSILON = 1.0e-14_R8P
      real(R8P)                                       :: x0, x1, x2, x3, f1, f2
      logical                                         :: left
      integer(I4P)                                    :: it

      x0 = xlow ; x3 = xhigh
      if (abs(xhigh - xhit) > abs(xhit - xlow)) then
         x1 = xhit ; x2 = xhit + (1.0_R8P - PHIM1) * (xhigh - xhit)
      else
         x2 = xhit ; x1 = xhit - (1.0_R8P - PHIM1) * (xhit - xlow)
      endif
      f1 = func%value_at(x1, host=host) ; f2 = func%value_at(x2, host=host)
      it = 0_I4P
      do while (abs(x3 - x0) > EPSILON * (abs(x1) + abs(x2)) .and. it < 500_I4P)
         it = it + 1_I4P
         if (maximize) then
            left = f2 > f1
         else
            left = f2 < f1
         endif
         if (left) then
            x0 = x1 ; x1 = x2 ; x2 = PHIM1 * x2 + (1.0_R8P - PHIM1) * x3
            f1 = f2 ; f2 = func%value_at(x2, host=host)
         else
            x3 = x2 ; x2 = x1 ; x1 = PHIM1 * x1 + (1.0_R8P - PHIM1) * x0
            f2 = f1 ; f1 = func%value_at(x1, host=host)
         endif
         if (abs(x1) + abs(x2) < EPSILON) exit
      enddo
      if (maximize .eqv. (f1 > f2)) then
         xhit = x1 ; yhit = f1
      else
         xhit = x2 ; yhit = f2
      endif
      endsubroutine golden
   endsubroutine sharpened

   subroutine above_below_base(curve, base, band)
   !< gnuplot's `filledcurves above|below` baseline adjustment.
   character(len=:), allocatable, intent(inout) :: curve
   real(R8P),        allocatable, intent(inout) :: base
   logical,                       intent(in)    :: band
   character(len=:), allocatable                :: rest, word, kept
   integer(I4P)                                 :: b
   logical                                      :: axis, side

   if (.not. allocated(curve)) return
   axis = .false. ; side = .false.
   rest = trim(adjustl(curve))
   do while (len(rest) > 0)
      b = index(rest, ' ', kind=I4P)
      if (b == 0_I4P) b = len(rest, kind=I4P) + 1_I4P
      word = rest(1:b - 1_I4P)
      rest = trim(adjustl(rest(min(b, len(rest, kind=I4P) + 1_I4P):)))
      if (is_word(word, 'x1 x2 y1 y2 y')) axis = .true.
      if (is_word(word, 'above below')) side = .true.
      if (index(word, '=') > 0) return
   enddo
   if (.not. side) return
   if (axis) then
      kept = '' ; rest = trim(adjustl(curve))
      do while (len(rest) > 0)
         b = index(rest, ' ', kind=I4P)
         if (b == 0_I4P) b = len(rest, kind=I4P) + 1_I4P
         word = rest(1:b - 1_I4P)
         rest = trim(adjustl(rest(min(b, len(rest, kind=I4P) + 1_I4P):)))
         if (.not. is_word(word, 'above below')) kept = kept//' '//word
      enddo
      curve = kept
   elseif (.not. band .and. .not. allocated(base)) then
      allocate(base, source=0.0_R8P)
   endif
   endsubroutine above_below_base

   subroutine filled_options(text, curve, base, bad)
   !< Parse `filledcurves` option words into `curve` and optional `base`.
   character(len=*),              intent(in)    :: text
   character(len=:), allocatable, intent(inout) :: curve
   real(R8P),        allocatable, intent(inout) :: base
   character(len=:), allocatable, intent(out)   :: bad
   character(len=:), allocatable                :: rest, word
   integer(I4P)                                 :: b
   real(R8P)                                    :: v

   bad = ''
   if (.not. allocated(curve)) curve = ''
   rest = trim(adjustl(text))
   do while (len(rest) > 0)
      b = index(rest, ' ', kind=I4P)
      if (b == 0_I4P) b = len(rest, kind=I4P) + 1_I4P
      word = rest(1:b - 1_I4P)
      rest = trim(adjustl(rest(min(b, len(rest, kind=I4P) + 1_I4P):)))
      if (is_word(word, 'closed x1 x2 above below y1 y2 y')) then
         curve = curve//' '//word
      elseif (index(word, 'x=') == 1 .or. index(word, 'x1=') == 1 .or. index(word, 'x2=') == 1) then
         if (.not. to_number(word(index(word, '=') + 1:), v)) then
            bad = word(1:index(word, '='))//'V needs a number, found "'//word//'"'
            return
         endif
         curve = curve//' '//word
      elseif (index(word, 'y=') == 1 .or. index(word, 'y1=') == 1 .or. index(word, 'y2=') == 1) then
         if (.not. to_number(word(index(word, '=') + 1:), v)) then
            bad = 'y=V needs a number, found "'//word//'"'
            return
         endif
         if (allocated(base)) deallocate(base)
         allocate(base, source=v)
      elseif (index(word, 'xy=') == 1 .and. index(word, ',') > 0) then
         curve = curve//' '//word
      else
         bad = 'unsupported option "'//word//'"'
         return
      endif
   enddo
   endsubroutine filled_options

   function read_whole(file, text) result(ok)
   !< The whole content of `file`, `ok` false if it cannot be read.
   character(len=*),              intent(in)  :: file
   character(len=:), allocatable, intent(out) :: text
   logical                                    :: ok
   integer(I4P)                               :: unit, bytes, status

   text = ''
   open(newunit=unit, file=file, access='stream', form='unformatted', action='read', status='old', iostat=status)
   ok = status == 0_I4P
   if (.not. ok) return
   inquire(unit=unit, size=bytes)
   allocate(character(len=max(0_I4P, bytes)) :: text)
   if (bytes > 0_I4P) read(unit, iostat=status) text
   close(unit)
   ok = status == 0_I4P
   endfunction read_whole

   function to_number(word, value) result(ok)
   !< Parse a number; false if malformed or beyond the real range.
   character(len=*), intent(in)  :: word
   real(R8P),        intent(out) :: value
   logical                       :: ok

   value = 0.0_R8P
   ok = verify(word, '0123456789+-.eEdD') == 0 .and. scan(word, '0123456789') > 0
   if (.not. ok) return
   call real_from_decimal(word, value, ok)
   endfunction to_number

   function vgrid_index(self, name) result(k)
   !< The voxel grid named `name` (`$grid`), 0 if none.
   class(script_state), intent(in) :: self
   character(len=*),    intent(in) :: name
   integer(I4P)                    :: k, j

   k = 0_I4P
   if (.not. allocated(self%vgrids)) return
   do j = 1_I4P, size(self%vgrids, kind=I4P)
      if (self%vgrids(j)%name == name) k = j
   enddo
   endfunction vgrid_index

   subroutine vgrid_ranges(self, iostat, iomsg)
   !< The active voxel grid's ranges and spacing.
   class(script_state),           intent(inout) :: self
   integer(I4P),                  intent(out)   :: iostat
   character(len=:), allocatable, intent(out)   :: iomsg
   integer(I4P)                                 :: a

   iostat = 0_I4P
   if (self%vgrid_active < 1_I4P) then
      call fail('vgrid must be set before use', iostat, iomsg)
      return
   endif
   associate(g => self%vgrids(self%vgrid_active), panel => self%figure%panels(self%figure%current))
      do a = 1_I4P, 3_I4P
         if (g%ranged(a)) cycle
         select case (a)
         case (1_I4P)
            if (panel%xaxis%min_fixed .and. panel%xaxis%max_fixed) then
               g%lo(a) = panel%xaxis%min_user ; g%hi(a) = panel%xaxis%max_user ; g%ranged(a) = .true.
            endif
         case (2_I4P)
            if (panel%yaxis%min_fixed .and. panel%yaxis%max_fixed) then
               g%lo(a) = panel%yaxis%min_user ; g%hi(a) = panel%yaxis%max_user ; g%ranged(a) = .true.
            endif
         case default
            if (panel%zaxis%min_fixed .and. panel%zaxis%max_fixed) then
               g%lo(a) = panel%zaxis%min_user ; g%hi(a) = panel%zaxis%max_user ; g%ranged(a) = .true.
            endif
         endselect
         if (.not. g%ranged(a)) then
            call fail('grid limits must be set before use', iostat, iomsg)
            return
         endif
      enddo
      call g%spacing
   endassociate
   endsubroutine vgrid_ranges

   pure function split_top(text, separator) result(parts)
   !< `text` split at `separator` characters outside parentheses, brackets and quotes.
   character(len=*), intent(in)  :: text
   character(len=1), intent(in)  :: separator
   character(len=:), allocatable :: parts(:)
   integer(I4P)                  :: k, depth, start, n, w
   character(len=1)              :: quote
   integer(I4P), allocatable     :: cuts(:)

   allocate(cuts(len(text) + 1))
   n = 0_I4P ; depth = 0_I4P ; quote = ' '
   do k = 1_I4P, len(text, kind=I4P)
      if (quote /= ' ') then
         if (text(k:k) == quote) quote = ' '
         cycle
      endif
      select case (text(k:k))
      case ('"', "'")
         quote = text(k:k)
      case ('(', '[', '{')
         depth = depth + 1_I4P
      case (')', ']', '}')
         depth = depth - 1_I4P
      case default
         if (text(k:k) == separator .and. depth == 0_I4P) then
            n = n + 1_I4P ; cuts(n) = k
         endif
      endselect
   enddo
   n = n + 1_I4P ; cuts(n) = len(text, kind=I4P) + 1_I4P
   w = 1_I4P ; start = 1_I4P
   do k = 1_I4P, n
      w = max(w, cuts(k) - start) ; start = cuts(k) + 1_I4P
   enddo
   allocate(character(len=w) :: parts(n))
   start = 1_I4P
   do k = 1_I4P, n
      parts(k) = text(start:cuts(k) - 1_I4P) ; start = cuts(k) + 1_I4P
   enddo
   endfunction split_top

   pure function voxel_word(tokens) result(yes)
   !< Whether a `set`/`unset` names a voxel option: `vgrid`, `vxrange`, `vyrange`, `vzrange`, `isosurface`.
   type(token_object), intent(in) :: tokens(:)
   logical                        :: yes

   yes = .false.
   if (size(tokens) < 2) return
   yes = keyword(tokens(2)%text, 'vgrid', 5_I4P) .or. keyword(tokens(2)%text, 'vxrange', 3_I4P) .or. &
         keyword(tokens(2)%text, 'vyrange', 3_I4P) .or. keyword(tokens(2)%text, 'vzrange', 3_I4P)
   if (keyword(tokens(1)%text, 'set', 2_I4P)) yes = yes .or. keyword(tokens(2)%text, 'isosurface', 7_I4P)
   endfunction voxel_word
endmodule foresight_script_loops
