!< foresight_mesh_fields, derived fields of a mesh: arithmetic and differential operators on blocks (windowed & vectorized).
module foresight_mesh_fields
!< foresight_mesh_fields, derived fields of a mesh: arithmetic and differential operators on blocks.
!<
!< High-performance windowed evaluation (Phase 3, step 3.4):
!< - All intermediate buffers (`columns`, `operand`, `sum_of`, `v`) are sized to the exact requested slice/line slab
!<   window (plus operator stencil halo), never full 3D block arrays.
!< - Differential operators use stride-1 inner `i` loops along every axis (with a fast uniform interior path) and full
!<   metric-Jacobian transformation on curvilinear blocks (`BLOCK_CURVILINEAR`).
!< - Expression evaluation takes a zero-copy fast path for plain columns, a 64-wide SIMD vectorized pure-real VM for
!<   arithmetic expressions, and compacted-column scalar fallback for general gnuplot expressions.
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite, ieee_is_nan, ieee_quiet_nan, ieee_value
use foresight_expression, only : expression_host, expression_object, symbols_object
use foresight_expression_ops, only : FUNCTIONS, OP_ADD, OP_COLUMN, OP_CONSTANT, OP_DIVIDE, OP_FUNCTION, OP_MULTIPLY, &
                                     OP_NEGATE, OP_POWER, OP_SUBTRACT
use foresight_format, only : int_str
use foresight_mesh, only : BLOCK_CURVILINEAR, BLOCK_RECTILINEAR, mesh_block, mesh_object
use foresight_mesh_slice, only : mesh_line, mesh_plane
use penf, only : I4P, I8P, R8P

implicit none
private
public :: field_expression
public :: line_field
public :: paint_plane
public :: sample_line
public :: slice_field

integer(I4P), parameter :: OP_DDX       = 1_I4P !< Derivative along x.
integer(I4P), parameter :: OP_DDY       = 2_I4P !< Derivative along y.
integer(I4P), parameter :: OP_DDZ       = 3_I4P !< Derivative along z.
integer(I4P), parameter :: OP_LAPLACIAN = 4_I4P !< Sum of second derivatives.
integer(I4P), parameter :: OP_GRAD      = 5_I4P !< Magnitude of the gradient.
integer(I4P), parameter :: VM_CHUNK     = 64_I4P !< Vector chunk width along stride-1 axis `i`.
character(len=9), parameter :: OPERATORS(5) = ['ddx      ', 'ddy      ', 'ddz      ', 'laplacian', 'grad     ']
character(len=*), parameter :: COMPUTED = '_mesh_op_' !< Names of the computed columns.
character(len=*), parameter :: LETTERS = 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ_'
character(len=*), parameter :: NAME_CHARS = LETTERS//'0123456789'

type :: operator_step
   !< One operator of a derived field: `op` applied to `operand`.
   integer(I4P)            :: op = 0_I4P !< OP_DDX .. OP_GRAD.
   type(expression_object) :: operand    !< Operand, compiled.
endtype operator_step

type :: field_expression
   !< A field of a mesh or an expression of its fields and constants, compiled.
   integer(I4P)                     :: plain = 0_I4P       !< Index of a plain field, 0 for an expression.
   integer(I4P)                     :: fields = 0_I4P      !< Fields of the mesh it was compiled for.
   type(operator_step), allocatable :: operators(:)        !< Operators, innermost first.
   type(expression_object)          :: expression          !< Whole expression, reading fields and operators.
   logical                          :: one_sided = .false. !< Set if a difference had to be one-sided.
   contains
      procedure, pass(self) :: compile         !< Compile a field or an expression for a mesh.
      procedure, pass(self) :: needs           !< Fields of the mesh it reads.
      procedure, pass(self) :: on_block        !< Compute full-block indexed values (public API).
      procedure, pass(self) :: on_block_window !< Compute values in a compact window-sized array.
endtype field_expression

contains
   subroutine compile(self, text, mesh, iostat, iomsg, symbols, degrees)
   !< Compile `text` for `mesh`: a field name, or an expression of its fields, constants and operators.
   class(field_expression),       intent(inout)        :: self    !< Field.
   character(len=*),              intent(in)           :: text    !< Field name or expression.
   type(mesh_object),             intent(in)           :: mesh    !< Mesh.
   integer(I4P),                  intent(out)          :: iostat  !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg   !< What is wrong.
   type(symbols_object),          intent(in), optional :: symbols !< User variables and functions.
   logical,                       intent(in), optional :: degrees !< Angles in degrees.
   type(symbols_object)                                :: known   !< Symbols + mesh constants.
   character(len=:), allocatable                       :: names   !< Column names.
   character(len=:), allocatable                       :: rest    !< Remaining text.
   character(len=:), allocatable                       :: name    !< Field name.
   integer(I4P)                                        :: op, first, open, close !< An operator.
   integer(I4P)                                        :: n, k    !< Counters.

   iostat = 0_I4P
   iomsg = ''
   self%one_sided = .false.
   self%fields = size(mesh%field_names, kind=I4P)
   if (allocated(self%operators)) deallocate(self%operators)
   self%plain = mesh%field_index(text)
   if (self%plain > 0_I4P) then
      allocate(self%operators(0))
      return
   endif
   if (len_trim(text) == 0) then
      call fail('no field asked for: '//mesh%names_list(), iostat, iomsg)
      return
   endif
   if (present(symbols)) known = symbols
   do k = 1_I4P, size(mesh%constant_names, kind=I4P)
      call known%set_value(trim(mesh%constant_names(k)), mesh%constant_values(k), .false.)
   enddo
   names = ''
   do k = 1_I4P, self%fields
      name = trim(mesh%field_names(k))
      if (.not. is_name(name)) name = 'mesh_field_'//int_str(int(k, I8P))
      names = names//name//' '
   enddo
   rest = text
   n = 0_I4P
   do
      call last_operator(rest, op, first, open, close)
      if (op == 0_I4P) exit
      if (close == 0_I4P) then
         call fail('unbalanced parentheses in '//trim(text), iostat, iomsg)
         return
      endif
      n = n + 1_I4P
      rest = rest(1:first - 1)//COMPUTED//int_str(int(n, I8P))//rest(close + 1:)
   enddo
   allocate(self%operators(n))
   rest = text
   do k = 1_I4P, n
      call last_operator(rest, op, first, open, close)
      self%operators(k)%op = op
      call self%operators(k)%operand%compile(rest(open + 1:close - 1), iostat, iomsg, symbols=known, sampled=trim(names), &
                                             degrees=degrees)
      if (iostat /= 0_I4P) then
         iomsg = iomsg//' ('//mesh%names_list()//')'
         return
      endif
      names = names//COMPUTED//int_str(int(k, I8P))//' '
      rest = rest(1:first - 1)//COMPUTED//int_str(int(k, I8P))//rest(close + 1:)
   enddo
   call self%expression%compile(rest, iostat, iomsg, symbols=known, sampled=trim(names), degrees=degrees)
   if (iostat /= 0_I4P) iomsg = iomsg//' ('//mesh%names_list()//')'
   endsubroutine compile

   pure function needs(self) result(fields)
   !< The fields of the mesh the expression reads, their indexes.
   class(field_expression), intent(in) :: self      !< Field.
   integer(I4P), allocatable           :: fields(:) !< Indexes.
   logical                             :: read(self%fields) !< Read.
   integer(I4P)                        :: f, k, n   !< Counters.

   read = .false.
   if (self%plain > 0_I4P) then
      read(self%plain) = .true.
   else
      do f = 1_I4P, self%fields
         read(f) = self%expression%reads_column(f)
         do k = 1_I4P, size(self%operators, kind=I4P)
            read(f) = read(f) .or. self%operators(k)%operand%reads_column(f)
         enddo
      enddo
   endif
   allocate(fields(count(read)))
   n = 0_I4P
   do f = 1_I4P, self%fields
      if (.not. read(f)) cycle
      n = n + 1_I4P
      fields(n) = f
   enddo
   endfunction needs

   subroutine on_block(self, mesh, b, window, v, layers, iostat, iomsg, host)
   !< Public full-block indexed wrapper around `on_block_window`.
   class(field_expression),       intent(inout)           :: self        !< Field.
   type(mesh_object),             intent(in)              :: mesh        !< Mesh.
   integer(I4P),                  intent(in)              :: b           !< Block.
   integer(I4P),                  intent(in)              :: window(2,3) !< Cells wanted.
   real(R8P), allocatable,        intent(out)             :: v(:,:,:)    !< Values (full stored shape).
   integer(I4P),                  intent(out)             :: layers(2,3) !< Valid ghost layers.
   integer(I4P),                  intent(out)             :: iostat      !< 0 on success.
   character(len=:), allocatable, intent(out)             :: iomsg       !< Error message.
   class(expression_host),        intent(inout), optional :: host        !< Interpreter.
   real(R8P), allocatable                                 :: vw(:,:,:)   !< Windowed values.
   integer(I4P)                                           :: v_lo(3), n(3), w1(3), w2(3) !< Bounds.

   call self%on_block_window(mesh, b, window, vw, v_lo, layers, iostat, iomsg, host)
   if (iostat /= 0_I4P) return
   n = mesh%blocks(b)%stored()
   if (all(v_lo == 1_I4P) .and. all(shape(vw, kind=I4P) == n)) then
      call move_alloc(vw, v)
   else
      allocate(v(n(1), n(2), n(3)))
      v = ieee_value(1.0_R8P, ieee_quiet_nan)
      w1 = v_lo
      w2 = v_lo + shape(vw, kind=I4P) - 1_I4P
      v(w1(1):w2(1), w1(2):w2(2), w1(3):w2(3)) = vw
   endif
   endsubroutine on_block

   subroutine on_block_window(self, mesh, b, window, v, v_lo, layers, iostat, iomsg, host)
   !< Compute the values of the field on block `b` ONLY inside `window`, allocating compact window-sized temporaries.
   class(field_expression),       intent(inout)           :: self        !< Field.
   type(mesh_object),             intent(in)              :: mesh        !< Mesh, needed fields in memory.
   integer(I4P),                  intent(in)              :: b           !< Block.
   integer(I4P),                  intent(in)              :: window(2,3) !< First and last block cell wanted.
   real(R8P), allocatable,        intent(out)             :: v(:,:,:)    !< Compact values `(w_hi - w_lo + 1)`.
   integer(I4P),                  intent(out)             :: v_lo(3)     !< Block index of `v(1,1,1)`.
   integer(I4P),                  intent(out)             :: layers(2,3) !< Valid ghost layers.
   integer(I4P),                  intent(out)             :: iostat      !< 0 on success.
   character(len=:), allocatable, intent(out)             :: iomsg       !< Error message.
   class(expression_host),        intent(inout), optional :: host        !< Interpreter.
   real(R8P),    allocatable                              :: columns(:,:,:,:) !< Windowed operator results.
   real(R8P),    allocatable                              :: operand(:,:,:)   !< Windowed operand.
   integer(I4P), allocatable                              :: depth(:,:,:)     !< Ghost layers per column.
   integer(I4P), allocatable                              :: fields(:)        !< Needed fields.
   integer(I4P)                                           :: wreq(2,3), halo_w(2,3), cur_w(2,3) !< Windows.
   integer(I4P)                                           :: h_lo(3), c_lo(3) !< Contiguous lower bounds.
   integer(I4P)                                           :: n(3), nop, pad, k, sh(3) !< Sizes.

   iostat = 0_I4P
   iomsg = ''
   n = mesh%blocks(b)%stored()
   fields = self%needs()
   do k = 1_I4P, size(fields, kind=I4P)
      if (.not. allocated(mesh%blocks(b)%fields(fields(k))%v)) then
         call fail('the field '//trim(mesh%field_names(fields(k)))//' of the block '//trim(mesh%blocks(b)%name)// &
                   ' is not in memory', iostat, iomsg)
         return
      endif
   enddo
   wreq(1, :) = max(1_I4P, window(1, :))
   wreq(2, :) = min(n, window(2, :))
   v_lo = wreq(1, :)
   if (self%plain > 0_I4P) then
      v = mesh%blocks(b)%fields(self%plain)%v(wreq(1, 1):wreq(2, 1), wreq(1, 2):wreq(2, 2), wreq(1, 3):wreq(2, 3))
      layers = mesh%blocks(b)%ghosts
      return
   endif

   nop = size(self%operators, kind=I4P)
   ! Curvilinear laplacian takes two passes; 3-point one-sided stencils at boundaries need +2 cells.
   pad = merge(max(nop + 1_I4P, 2_I4P), 0_I4P, nop > 0_I4P)
   if (mesh%blocks(b)%kind == BLOCK_CURVILINEAR .and. nop > 0_I4P) pad = max(2_I4P * nop, 2_I4P)
   halo_w(1, :) = max(1_I4P, wreq(1, :) - pad)
   halo_w(2, :) = min(n, wreq(2, :) + pad)
   h_lo = halo_w(1, :)
   sh = halo_w(2, :) - halo_w(1, :) + 1_I4P

   allocate(columns(sh(1), sh(2), sh(3), nop))
   allocate(depth(2, 3, self%fields + nop))
   do k = 1_I4P, self%fields
      depth(:, :, k) = mesh%blocks(b)%ghosts
   enddo
   do k = 1_I4P, nop
      cur_w = halo_w
      c_lo = cur_w(1, :)
      call evaluate_cells(self%operators(k)%operand, mesh%blocks(b), self%fields, columns, h_lo, depth, &
                          k - 1_I4P, cur_w, operand, layers, host)
      call differences(self%operators(k)%op, mesh%blocks(b), mesh%null_axis, operand, c_lo, layers, cur_w, &
                       columns(:, :, :, k), h_lo, depth(:, :, self%fields + k), self%one_sided)
   enddo
   call evaluate_cells(self%expression, mesh%blocks(b), self%fields, columns, h_lo, depth, nop, &
                       wreq, v, layers, host)
   endsubroutine on_block_window

   subroutine evaluate_cells(expression, block, fields, columns, col_lo, depth, computed_columns, window, v, layers, host)
   !< Evaluate `expression` on `window` into compact array `v(window(2,:) - window(1,:) + 1)`.
   type(expression_object), intent(in)              :: expression       !< Compiled expression.
   type(mesh_block),        intent(in)              :: block            !< Block.
   integer(I4P),            intent(in)              :: fields           !< Mesh field count.
   real(R8P),               intent(in)              :: columns(:,:,:,:) !< Windowed operator results.
   integer(I4P),            intent(in)              :: col_lo(3)        !< Block index of `columns(1,1,1,:)`.
   integer(I4P),            intent(in)              :: depth(:,:,:)     !< Valid ghost layers per column.
   integer(I4P),            intent(in)              :: computed_columns !< Operators computed so far.
   integer(I4P),            intent(in)              :: window(2,3)      !< Target block cell range.
   real(R8P), allocatable,  intent(out)             :: v(:,:,:)         !< Compact output array.
   integer(I4P),            intent(out)             :: layers(2,3)      !< Valid ghost layers.
   class(expression_host),  intent(inout), optional :: host             !< Interpreter.
   real(R8P)                                        :: row(fields + computed_columns) !< Row for scalar fallback.
   integer(I4P)                                     :: used_idx(fields + computed_columns), n_used !< Active columns.
   integer(I4P)                                     :: first(3), last(3), sh(3), off(3), coff(3) !< Index maps.
   integer(I4P)                                     :: i, j, k, c, u, pc !< Counters.
   integer(I4P)                                     :: w1(3), w2(3), c1(3), c2(3) !< Slice bounds.

   off = window(1, :) - 1_I4P
   coff = col_lo - 1_I4P
   sh = window(2, :) - window(1, :) + 1_I4P
   allocate(v(sh(1), sh(2), sh(3)))
   layers = block%ghosts
   n_used = 0_I4P
   do c = 1_I4P, fields + computed_columns
      if (expression%reads_column(c)) then
         n_used = n_used + 1_I4P
         used_idx(n_used) = c
         layers = min(layers, depth(:, :, c))
      endif
   enddo
   first = max(window(1, :), block%ghosts(1, :) + 1_I4P - layers(1, :))
   last = min(window(2, :), block%ghosts(1, :) + block%cells + layers(2, :))
   if (any(first > window(1, :)) .or. any(last < window(2, :))) v = ieee_value(1.0_R8P, ieee_quiet_nan)
   if (any(first > last)) return

   ! Fast path 1: expression is a single plain column (e.g. `p` or `_mesh_op_1`) -> contiguous slice copy, 0 VM calls!
   pc = single_column_of(expression)
   if (pc > 0_I4P) then
      w1 = first - off ; w2 = last - off
      if (pc <= fields) then
         v(w1(1):w2(1), w1(2):w2(2), w1(3):w2(3)) = &
            block%fields(pc)%v(first(1):last(1), first(2):last(2), first(3):last(3))
      else
         c1 = first - coff ; c2 = last - coff
         v(w1(1):w2(1), w1(2):w2(2), w1(3):w2(3)) = &
            columns(c1(1):c2(1), c1(2):c2(2), c1(3):c2(3), pc - fields)
      endif
      return
   endif

   ! Fast path 2: pure-real arithmetic expression -> 64-wide SIMD vectorized chunk VM!
   if (can_vectorize(expression)) then
      call evaluate_vectorized(expression, block, fields, columns, coff, first, last, off, v)
      return
   endif

   ! General fallback: scalar gnuplot expression evaluator with compacted column gather
   row = ieee_value(1.0_R8P, ieee_quiet_nan)
   do k = first(3), last(3)
      do j = first(2), last(2)
         do i = first(1), last(1)
            do u = 1_I4P, n_used
               c = used_idx(u)
               if (c <= fields) then
                  row(c) = block%fields(c)%v(i, j, k)
               else
                  row(c) = columns(i - coff(1), j - coff(2), k - coff(3), c - fields)
               endif
            enddo
            v(i - off(1), j - off(2), k - off(3)) = expression%evaluate(row, 0_I4P, host=host)
         enddo
      enddo
   enddo
   endsubroutine evaluate_cells

   pure function single_column_of(expr) result(col)
   !< Return column index `> 0` if `expr` is literally a single `OP_COLUMN` instruction, else `0`.
   type(expression_object), intent(in) :: expr !< Compiled expression.
   integer(I4P)                        :: col  !< Column index or 0.

   col = 0_I4P
   if (.not. allocated(expr%code)) return
   if (size(expr%code) == 1) then
      if (expr%code(1)%op == OP_COLUMN .and. expr%code(1)%arg >= 1_I4P) col = expr%code(1)%arg
   endif
   endfunction single_column_of

   pure function can_vectorize(expr) result(yes)
   !< Whether `expr%code` uses only pure-real SIMD-safe arithmetic opcodes (no strings, branches, recursion, blocks).
   type(expression_object), intent(in) :: expr !< Compiled expression.
   logical                             :: yes  !< Vectorizable.
   integer(I4P)                        :: ip, fn !< Instruction, function index.
   character(len=16)                   :: fname !< Function name.

   yes = .false.
   if (.not. allocated(expr%code) .or. expr%recursive .or. expr%degrees) return
   if (expr%depth < 1_I4P .or. expr%depth > 64_I4P) return
   do ip = 1_I4P, size(expr%code, kind=I4P)
      select case (expr%code(ip)%op)
      case (OP_CONSTANT)
         if (expr%code(ip)%v%is_string .or. expr%code(ip)%v%is_undef .or. expr%code(ip)%v%im /= 0.0_R8P) return
      case (OP_COLUMN)
         if (expr%code(ip)%arg < 1_I4P) return
      case (OP_NEGATE, OP_ADD, OP_SUBTRACT, OP_MULTIPLY, OP_DIVIDE, OP_POWER)
         continue
      case (OP_FUNCTION)
         fn = expr%code(ip)%arg
         if (fn < 1_I4P .or. fn > size(FUNCTIONS, kind=I4P)) return
         fname = trim(FUNCTIONS(fn))
         select case (trim(fname))
         case ('abs', 'sqrt', 'exp', 'log', 'log10', 'sin', 'cos', 'tan', 'sinh', 'cosh', 'tanh')
            continue
         case default
            return
         endselect
      case default
         return
      endselect
   enddo
   yes = .true.
   endfunction can_vectorize

   pure subroutine evaluate_vectorized(expr, block, fields, columns, coff, first, last, off, v)
   !< Evaluate a pure-real expression in contiguous stride-1 `VM_CHUNK`-wide chunks along `i`.
   type(expression_object), intent(in)    :: expr            !< Compiled expression.
   type(mesh_block),        intent(in)    :: block           !< Block.
   integer(I4P),            intent(in)    :: fields          !< Mesh field count.
   real(R8P),               intent(in)    :: columns(:,:,:,:) !< Windowed operator results.
   integer(I4P),            intent(in)    :: coff(3)         !< Offset `col_lo - 1`.
   integer(I4P),            intent(in)    :: first(3), last(3) !< Active block indices.
   integer(I4P),            intent(in)    :: off(3)          !< Offset `window(1,:) - 1`.
   real(R8P),               intent(inout) :: v(:,:,:)        !< Output compact array.
   real(R8P)                              :: stk(VM_CHUNK, max(expr%depth, 1_I4P)) !< Vector stack.
   real(R8P)                              :: cval, nan_v, base, expo !< Constants, temporaries.
   integer(I4P)                           :: k, j, i0, i1, m, ip, sp, col, ii, kc, jc, ic0, ic1, ncode !< Counters.
   character(len=16)                      :: fname           !< Math function name.

   nan_v = ieee_value(1.0_R8P, ieee_quiet_nan)
   ncode = size(expr%code, kind=I4P)
   do k = first(3), last(3)
      kc = k - coff(3)
      do j = first(2), last(2)
         jc = j - coff(2)
         do i0 = first(1), last(1), VM_CHUNK
            i1 = min(i0 + VM_CHUNK - 1_I4P, last(1))
            m = i1 - i0 + 1_I4P
            ic0 = i0 - coff(1) ; ic1 = i1 - coff(1)
            sp = 0_I4P
            do ip = 1_I4P, ncode
               select case (expr%code(ip)%op)
               case (OP_CONSTANT)
                  sp = sp + 1_I4P
                  cval = expr%code(ip)%v%r
                  if (expr%code(ip)%v%is_int) cval = real(expr%code(ip)%v%i, R8P)
                  stk(1:m, sp) = cval
               case (OP_COLUMN)
                  sp = sp + 1_I4P
                  col = expr%code(ip)%arg
                  if (col <= fields) then
                     stk(1:m, sp) = block%fields(col)%v(i0:i1, j, k)
                  else
                     stk(1:m, sp) = columns(ic0:ic1, jc, kc, col - fields)
                  endif
               case (OP_NEGATE)
                  stk(1:m, sp) = -stk(1:m, sp)
               case (OP_ADD)
                  stk(1:m, sp - 1_I4P) = stk(1:m, sp - 1_I4P) + stk(1:m, sp)
                  sp = sp - 1_I4P
               case (OP_SUBTRACT)
                  stk(1:m, sp - 1_I4P) = stk(1:m, sp - 1_I4P) - stk(1:m, sp)
                  sp = sp - 1_I4P
               case (OP_MULTIPLY)
                  stk(1:m, sp - 1_I4P) = stk(1:m, sp - 1_I4P) * stk(1:m, sp)
                  sp = sp - 1_I4P
               case (OP_DIVIDE)
                  do ii = 1_I4P, m
                     if (stk(ii, sp) == 0.0_R8P .or. .not. ieee_is_finite(stk(ii, sp))) then
                        stk(ii, sp - 1_I4P) = nan_v
                     else
                        stk(ii, sp - 1_I4P) = stk(ii, sp - 1_I4P) / stk(ii, sp)
                     endif
                  enddo
                  sp = sp - 1_I4P
               case (OP_POWER)
                  do ii = 1_I4P, m
                     base = stk(ii, sp - 1_I4P)
                     expo = stk(ii, sp)
                     if (expo == 2.0_R8P) then
                        stk(ii, sp - 1_I4P) = base * base
                     elseif (expo == 0.5_R8P) then
                        stk(ii, sp - 1_I4P) = merge(sqrt(max(base, 0.0_R8P)), nan_v, base >= 0.0_R8P)
                     elseif (base > 0.0_R8P) then
                        stk(ii, sp - 1_I4P) = base**expo
                     elseif (base == 0.0_R8P .and. expo > 0.0_R8P) then
                        stk(ii, sp - 1_I4P) = 0.0_R8P
                     elseif (abs(expo - anint(expo)) == 0.0_R8P .and. abs(expo) <= 100.0_R8P) then
                        stk(ii, sp - 1_I4P) = base**nint(expo, I4P)
                     else
                        stk(ii, sp - 1_I4P) = nan_v
                     endif
                  enddo
                  sp = sp - 1_I4P
               case (OP_FUNCTION)
                  fname = trim(FUNCTIONS(expr%code(ip)%arg))
                  select case (trim(fname))
                  case ('abs')
                     stk(1:m, sp) = abs(stk(1:m, sp))
                  case ('sqrt')
                     do ii = 1_I4P, m
                        if (stk(ii, sp) >= 0.0_R8P) then
                           stk(ii, sp) = sqrt(stk(ii, sp))
                        else
                           stk(ii, sp) = nan_v
                        endif
                     enddo
                  case ('exp')
                     do ii = 1_I4P, m
                        if (stk(ii, sp) < 700.0_R8P) then
                           stk(ii, sp) = exp(stk(ii, sp))
                        else
                           stk(ii, sp) = nan_v
                        endif
                     enddo
                  case ('log')
                     do ii = 1_I4P, m
                        if (stk(ii, sp) > 0.0_R8P) then
                           stk(ii, sp) = log(stk(ii, sp))
                        else
                           stk(ii, sp) = nan_v
                        endif
                     enddo
                  case ('log10')
                     do ii = 1_I4P, m
                        if (stk(ii, sp) > 0.0_R8P) then
                           stk(ii, sp) = log10(stk(ii, sp))
                        else
                           stk(ii, sp) = nan_v
                        endif
                     enddo
                  case ('sin')
                     stk(1:m, sp) = sin(stk(1:m, sp))
                  case ('cos')
                     stk(1:m, sp) = cos(stk(1:m, sp))
                  case ('tan')
                     stk(1:m, sp) = tan(stk(1:m, sp))
                  case ('sinh')
                     stk(1:m, sp) = sinh(stk(1:m, sp))
                  case ('cosh')
                     stk(1:m, sp) = cosh(stk(1:m, sp))
                  case ('tanh')
                     stk(1:m, sp) = tanh(stk(1:m, sp))
                  endselect
               endselect
            enddo
            v(i0 - off(1):i1 - off(1), j - off(2), k - off(3)) = stk(1:m, 1)
         enddo
      enddo
   enddo
   endsubroutine evaluate_vectorized

   !--- Differential operators (stride-1 uniform/rectilinear + curvilinear metric Jacobian) -----------------------------

   pure subroutine differences(op, block, null_axis, f, f_lo, layers, window, d, d_lo, left, one_sided)
   !< Apply operator `op` to compact array `f` (starting at block index `f_lo`) and write into `d` (starting at `d_lo`).
   integer(I4P),     intent(in)    :: op           !< Operator.
   type(mesh_block), intent(in)    :: block        !< Block.
   logical,          intent(in)    :: null_axis(3) !< Null axes.
   real(R8P),        intent(in)    :: f(:,:,:)     !< Operand values.
   integer(I4P),     intent(in)    :: f_lo(3)      !< Block index of `f(1,1,1)`.
   integer(I4P),     intent(in)    :: layers(2,3)  !< Valid ghost layers of `f`.
   integer(I4P),     intent(in)    :: window(2,3)  !< Active block cell range.
   real(R8P),        intent(out)   :: d(:,:,:)     !< Result array.
   integer(I4P),     intent(in)    :: d_lo(3)      !< Block index of `d(1,1,1)`.
   integer(I4P),     intent(out)   :: left(2,3)    !< Remaining valid ghost layers.
   logical,          intent(inout) :: one_sided    !< Set if a difference was one-sided.
   integer(I4P)                    :: low(3), high(3), first(3), last(3) !< Block index ranges.
   integer(I4P)                    :: foff(3), doff(3), order, a, m, i, j, k !< Indexing.
   integer(I4P)                    :: i_int0, i_int1, s(3), s_x(3) !< Stencils.
   real(R8P)                       :: w(3), w_x(3), inv2h, invh2, t !< Weights.
   real(R8P), allocatable          :: sum_of(:,:,:) !< Compact accumulator `(first:last)`.
   integer(I4P)                    :: sh(3), soff(3) !< Accumulator bounds.

   if (block%kind == BLOCK_CURVILINEAR .and. allocated(block%xyz)) then
      call differences_curvilinear(op, block, null_axis, f, f_lo, layers, window, d, d_lo, left, one_sided)
      return
   endif

   foff = f_lo - 1_I4P
   doff = d_lo - 1_I4P
   left = layers
   do a = 1_I4P, 3_I4P
      if (.not. null_axis(a)) left(:, a) = max(layers(:, a) - 1_I4P, 0_I4P)
   enddo
   low = max(window(1, :), block%ghosts(1, :) + 1_I4P - layers(1, :))
   high = min(window(2, :), block%ghosts(1, :) + block%cells + layers(2, :))
   first = max(window(1, :), block%ghosts(1, :) + 1_I4P - left(1, :))
   last = min(window(2, :), block%ghosts(1, :) + block%cells + left(2, :))

   if (any(first > d_lo) .or. any(last < d_lo + shape(d, kind=I4P) - 1_I4P)) d = ieee_value(1.0_R8P, ieee_quiet_nan)
   if (any(first > last)) return

   order = merge(2_I4P, 1_I4P, op == OP_LAPLACIAN)
   sh = last - first + 1_I4P
   soff = first - 1_I4P
   allocate(sum_of(sh(1), sh(2), sh(3)))
   sum_of = 0.0_R8P

   do a = 1_I4P, 3_I4P
      if (op >= OP_DDX .and. op < OP_LAPLACIAN .and. a /= op - OP_DDX + 1_I4P) cycle
      if (null_axis(a)) cycle
      if (first(a) - 1_I4P < block%ghosts(1, a) + 1_I4P - layers(1, a) .or. &
          last(a) + 1_I4P > block%ghosts(1, a) + block%cells(a) + layers(2, a)) one_sided = .true.

      select case (a)
      case (1_I4P)
         ! Stride-1 inner `i` loop! Fast path for uniform interior cells.
         if (block%kind /= BLOCK_RECTILINEAR) then
            i_int0 = max(first(1), low(1) + 1_I4P)
            i_int1 = min(last(1), high(1) - 1_I4P)
            inv2h = 0.5_R8P / block%spacing(1)
            invh2 = 1.0_R8P / (block%spacing(1)**2)
            do k = first(3), last(3)
               do j = first(2), last(2)
                  ! Left boundary (if one-sided)
                  do i = first(1), min(i_int0 - 1_I4P, last(1))
                     call stencil(block, 1_I4P, i, low(1), high(1), order, s_x, w_x)
                     t = w_x(1) * f(s_x(1) - foff(1), j - foff(2), k - foff(3)) + &
                         w_x(2) * f(s_x(2) - foff(1), j - foff(2), k - foff(3)) + &
                         w_x(3) * f(s_x(3) - foff(1), j - foff(2), k - foff(3))
                     sum_of(i - soff(1), j - soff(2), k - soff(3)) = sum_of(i - soff(1), j - soff(2), k - soff(3)) + &
                                                                     merge(t * t, t, op == OP_GRAD)
                  enddo
                  ! Interior stride-1 vectorized loop
                  if (op == OP_GRAD) then
                     do i = i_int0, i_int1
                        t = inv2h * (f(i + 1_I4P - foff(1), j - foff(2), k - foff(3)) - &
                                     f(i - 1_I4P - foff(1), j - foff(2), k - foff(3)))
                        sum_of(i - soff(1), j - soff(2), k - soff(3)) = sum_of(i - soff(1), j - soff(2), k - soff(3)) + t * t
                     enddo
                  elseif (op == OP_LAPLACIAN) then
                     do i = i_int0, i_int1
                        t = invh2 * (f(i + 1_I4P - foff(1), j - foff(2), k - foff(3)) - &
                                     2.0_R8P * f(i - foff(1), j - foff(2), k - foff(3)) + &
                                     f(i - 1_I4P - foff(1), j - foff(2), k - foff(3)))
                        sum_of(i - soff(1), j - soff(2), k - soff(3)) = sum_of(i - soff(1), j - soff(2), k - soff(3)) + t
                     enddo
                  else
                     do i = i_int0, i_int1
                        t = inv2h * (f(i + 1_I4P - foff(1), j - foff(2), k - foff(3)) - &
                                     f(i - 1_I4P - foff(1), j - foff(2), k - foff(3)))
                        sum_of(i - soff(1), j - soff(2), k - soff(3)) = sum_of(i - soff(1), j - soff(2), k - soff(3)) + t
                     enddo
                  endif
                  ! Right boundary (if one-sided)
                  do i = max(i_int1 + 1_I4P, first(1)), last(1)
                     call stencil(block, 1_I4P, i, low(1), high(1), order, s_x, w_x)
                     t = w_x(1) * f(s_x(1) - foff(1), j - foff(2), k - foff(3)) + &
                         w_x(2) * f(s_x(2) - foff(1), j - foff(2), k - foff(3)) + &
                         w_x(3) * f(s_x(3) - foff(1), j - foff(2), k - foff(3))
                     sum_of(i - soff(1), j - soff(2), k - soff(3)) = sum_of(i - soff(1), j - soff(2), k - soff(3)) + &
                                                                     merge(t * t, t, op == OP_GRAD)
                  enddo
               enddo
            enddo
         else
            block
               integer(I4P) :: sx(3, sh(1))
               real(R8P)    :: wx(3, sh(1))
               do i = first(1), last(1)
                  call stencil(block, 1_I4P, i, low(1), high(1), order, sx(:, i - soff(1)), wx(:, i - soff(1)))
               enddo
               sx = sx - foff(1)
               do k = first(3), last(3)
                  do j = first(2), last(2)
                     do i = 1_I4P, sh(1)
                        t = wx(1, i) * f(sx(1, i), j - foff(2), k - foff(3)) + &
                            wx(2, i) * f(sx(2, i), j - foff(2), k - foff(3)) + &
                            wx(3, i) * f(sx(3, i), j - foff(2), k - foff(3))
                        sum_of(i, j - soff(2), k - soff(3)) = sum_of(i, j - soff(2), k - soff(3)) + &
                                                              merge(t * t, t, op == OP_GRAD)
                     enddo
                  enddo
               enddo
            endblock
         endif
      case (2_I4P)
         do m = first(2), last(2)
            call stencil(block, 2_I4P, m, low(2), high(2), order, s, w)
            s = s - foff(2)
            if (op == OP_GRAD) then
               do k = first(3), last(3)
                  do i = first(1), last(1)
                     t = w(1) * f(i - foff(1), s(1), k - foff(3)) + &
                         w(2) * f(i - foff(1), s(2), k - foff(3)) + &
                         w(3) * f(i - foff(1), s(3), k - foff(3))
                     sum_of(i - soff(1), m - soff(2), k - soff(3)) = sum_of(i - soff(1), m - soff(2), k - soff(3)) + t * t
                  enddo
               enddo
            else
               do k = first(3), last(3)
                  do i = first(1), last(1)
                     t = w(1) * f(i - foff(1), s(1), k - foff(3)) + &
                         w(2) * f(i - foff(1), s(2), k - foff(3)) + &
                         w(3) * f(i - foff(1), s(3), k - foff(3))
                     sum_of(i - soff(1), m - soff(2), k - soff(3)) = sum_of(i - soff(1), m - soff(2), k - soff(3)) + t
                  enddo
               enddo
            endif
         enddo
      case default
         do m = first(3), last(3)
            call stencil(block, 3_I4P, m, low(3), high(3), order, s, w)
            s = s - foff(3)
            if (op == OP_GRAD) then
               do j = first(2), last(2)
                  do i = first(1), last(1)
                     t = w(1) * f(i - foff(1), j - foff(2), s(1)) + &
                         w(2) * f(i - foff(1), j - foff(2), s(2)) + &
                         w(3) * f(i - foff(1), j - foff(2), s(3))
                     sum_of(i - soff(1), j - soff(2), m - soff(3)) = sum_of(i - soff(1), j - soff(2), m - soff(3)) + t * t
                  enddo
               enddo
            else
               do j = first(2), last(2)
                  do i = first(1), last(1)
                     t = w(1) * f(i - foff(1), j - foff(2), s(1)) + &
                         w(2) * f(i - foff(1), j - foff(2), s(2)) + &
                         w(3) * f(i - foff(1), j - foff(2), s(3))
                     sum_of(i - soff(1), j - soff(2), m - soff(3)) = sum_of(i - soff(1), j - soff(2), m - soff(3)) + t
                  enddo
               enddo
            endif
         enddo
      endselect
   enddo

   if (op == OP_GRAD) then
      do k = first(3), last(3)
         do j = first(2), last(2)
            do i = first(1), last(1)
               d(i - doff(1), j - doff(2), k - doff(3)) = sqrt(sum_of(i - soff(1), j - soff(2), k - soff(3)))
            enddo
         enddo
      enddo
   else
      do k = first(3), last(3)
         do j = first(2), last(2)
            do i = first(1), last(1)
               d(i - doff(1), j - doff(2), k - doff(3)) = sum_of(i - soff(1), j - soff(2), k - soff(3))
            enddo
         enddo
      enddo
   endif
   endsubroutine differences

   pure subroutine differences_curvilinear(op, block, null_axis, f, f_lo, layers, window, d, d_lo, left, one_sided)
   !< Curvilinear physical derivatives via computational-space 2nd-order differences + metric Jacobian inversion `J^{-T}`.
   integer(I4P),     intent(in)    :: op           !< Operator.
   type(mesh_block), intent(in)    :: block        !< Curvilinear block.
   logical,          intent(in)    :: null_axis(3) !< Null axes.
   real(R8P),        intent(in)    :: f(:,:,:)     !< Operand values.
   integer(I4P),     intent(in)    :: f_lo(3)      !< Block index of `f(1,1,1)`.
   integer(I4P),     intent(in)    :: layers(2,3)  !< Valid ghost layers.
   integer(I4P),     intent(in)    :: window(2,3)  !< Target block cells.
   real(R8P),        intent(out)   :: d(:,:,:)     !< Output array.
   integer(I4P),     intent(in)    :: d_lo(3)      !< Block index of `d(1,1,1)`.
   integer(I4P),     intent(out)   :: left(2,3)    !< Remaining ghost layers.
   logical,          intent(inout) :: one_sided    !< One-sided flag.
   integer(I4P)                    :: low(3), high(3), first(3), last(3), a, i, j, k !< Bounds.
   integer(I4P)                    :: doff(3), l1(2,3), sh(3) !< Offsets.
   real(R8P), allocatable          :: gx(:,:,:), gy(:,:,:), gz(:,:,:), gxx(:,:,:), gyy(:,:,:), gzz(:,:,:) !< Gradients.

   doff = d_lo - 1_I4P
   low = max(window(1, :), block%ghosts(1, :) + 1_I4P - layers(1, :))
   high = min(window(2, :), block%ghosts(1, :) + block%cells + layers(2, :))
   left = layers
   do a = 1_I4P, 3_I4P
      if (.not. null_axis(a)) left(:, a) = max(layers(:, a) - 1_I4P, 0_I4P)
   enddo
   first = max(window(1, :), block%ghosts(1, :) + 1_I4P - left(1, :))
   last = min(window(2, :), block%ghosts(1, :) + block%cells + left(2, :))
   d = ieee_value(1.0_R8P, ieee_quiet_nan)
   if (any(first > last)) return

   do a = 1_I4P, 3_I4P
      if (.not. null_axis(a)) then
         if (first(a) - 1_I4P < block%ghosts(1, a) + 1_I4P - layers(1, a) .or. &
             last(a) + 1_I4P > block%ghosts(1, a) + block%cells(a) + layers(2, a)) one_sided = .true.
      endif
   enddo

   sh = last - first + 1_I4P
   allocate(gx(sh(1), sh(2), sh(3)), gy(sh(1), sh(2), sh(3)), gz(sh(1), sh(2), sh(3)))
   call curvilinear_gradient(block, null_axis, f, f_lo, low, high, first, last, gx, gy, gz)

   select case (op)
   case (OP_DDX)
      d(first(1)-doff(1):last(1)-doff(1), first(2)-doff(2):last(2)-doff(2), first(3)-doff(3):last(3)-doff(3)) = gx
   case (OP_DDY)
      d(first(1)-doff(1):last(1)-doff(1), first(2)-doff(2):last(2)-doff(2), first(3)-doff(3):last(3)-doff(3)) = gy
   case (OP_DDZ)
      d(first(1)-doff(1):last(1)-doff(1), first(2)-doff(2):last(2)-doff(2), first(3)-doff(3):last(3)-doff(3)) = gz
   case (OP_GRAD)
      do k = 1_I4P, sh(3)
         do j = 1_I4P, sh(2)
            do i = 1_I4P, sh(1)
               d(first(1) + i - 1_I4P - doff(1), first(2) + j - 1_I4P - doff(2), first(3) + k - 1_I4P - doff(3)) = &
                  sqrt(gx(i, j, k)**2 + gy(i, j, k)**2 + gz(i, j, k)**2)
            enddo
         enddo
      enddo
   case (OP_LAPLACIAN)
      ! Physical divergence of the physical gradient: div(grad(f))
      l1 = left
      do a = 1_I4P, 3_I4P
         if (.not. null_axis(a)) left(:, a) = max(l1(:, a) - 1_I4P, 0_I4P)
      enddo
      allocate(gxx(sh(1), sh(2), sh(3)), gyy(sh(1), sh(2), sh(3)), gzz(sh(1), sh(2), sh(3)))
      call curvilinear_gradient_comp(block, null_axis, gx, first, first, last, first, last, 1_I4P, gxx)
      call curvilinear_gradient_comp(block, null_axis, gy, first, first, last, first, last, 2_I4P, gyy)
      call curvilinear_gradient_comp(block, null_axis, gz, first, first, last, first, last, 3_I4P, gzz)
      do k = 1_I4P, sh(3)
         do j = 1_I4P, sh(2)
            do i = 1_I4P, sh(1)
               d(first(1) + i - 1_I4P - doff(1), first(2) + j - 1_I4P - doff(2), first(3) + k - 1_I4P - doff(3)) = &
                  gxx(i, j, k) + gyy(i, j, k) + gzz(i, j, k)
            enddo
         enddo
      enddo
   endselect
   endsubroutine differences_curvilinear

   pure subroutine curvilinear_gradient(block, null_axis, f, f_lo, low, high, first, last, gx, gy, gz)
   !< Compute physical gradient `(gx, gy, gz)` on `first:last` via index-space differences and metric Jacobian inversion.
   type(mesh_block), intent(in)  :: block              !< Curvilinear block.
   logical,          intent(in)  :: null_axis(3)       !< Null axes.
   real(R8P),        intent(in)  :: f(:,:,:)           !< Field on window starting at `f_lo`.
   integer(I4P),     intent(in)  :: f_lo(3), low(3), high(3), first(3), last(3) !< Bounds.
   real(R8P),        intent(out) :: gx(:,:,:), gy(:,:,:), gz(:,:,:) !< Physical derivatives.
   integer(I4P)                  :: i, j, k, foff(3), s1(3), s2(3), s3(3), l !< Indexing.
   real(R8P)                     :: w1(3), w2(3), w3(3), df(3), jac(3, 3), g(3), det !< Stencils & Jacobian.
   real(R8P)                     :: p1(3), p2(3), p3(3) !< Cell centers.

   foff = f_lo - 1_I4P
   do k = first(3), last(3)
      call idx_stencil(k, low(3), high(3), s3, w3)
      do j = first(2), last(2)
         call idx_stencil(j, low(2), high(2), s2, w2)
         do i = first(1), last(1)
            call idx_stencil(i, low(1), high(1), s1, w1)
            df = 0.0_R8P
            jac = 0.0_R8P
            if (.not. null_axis(1)) then
               df(1) = w1(1) * f(s1(1)-foff(1), j-foff(2), k-foff(3)) + &
                       w1(2) * f(s1(2)-foff(1), j-foff(2), k-foff(3)) + &
                       w1(3) * f(s1(3)-foff(1), j-foff(2), k-foff(3))
               p1 = block%cell_center(s1(1), j, k) ; p2 = block%cell_center(s1(2), j, k) ; p3 = block%cell_center(s1(3), j, k)
               jac(1, :) = w1(1) * p1 + w1(2) * p2 + w1(3) * p3
            else
               jac(1, 1) = 1.0_R8P
            endif
            if (.not. null_axis(2)) then
               df(2) = w2(1) * f(i-foff(1), s2(1)-foff(2), k-foff(3)) + &
                       w2(2) * f(i-foff(1), s2(2)-foff(2), k-foff(3)) + &
                       w2(3) * f(i-foff(1), s2(3)-foff(2), k-foff(3))
               p1 = block%cell_center(i, s2(1), k) ; p2 = block%cell_center(i, s2(2), k) ; p3 = block%cell_center(i, s2(3), k)
               jac(2, :) = w2(1) * p1 + w2(2) * p2 + w2(3) * p3
            else
               jac(2, 2) = 1.0_R8P
            endif
            if (.not. null_axis(3)) then
               df(3) = w3(1) * f(i-foff(1), j-foff(2), s3(1)-foff(3)) + &
                       w3(2) * f(i-foff(1), j-foff(2), s3(2)-foff(3)) + &
                       w3(3) * f(i-foff(1), j-foff(2), s3(3)-foff(3))
               p1 = block%cell_center(i, j, s3(1)) ; p2 = block%cell_center(i, j, s3(2)) ; p3 = block%cell_center(i, j, s3(3))
               jac(3, :) = w3(1) * p1 + w3(2) * p2 + w3(3) * p3
            else
               jac(3, 3) = 1.0_R8P
            endif
            ! Note: jac(m, :) = dx/dxi_m, so jac * grad_x(f) = df/dxi
            call solve_3x3(jac, df, g, det)
            do l = 1_I4P, 3_I4P
               if (null_axis(l)) g(l) = 0.0_R8P
            enddo
            gx(i - first(1) + 1_I4P, j - first(2) + 1_I4P, k - first(3) + 1_I4P) = g(1)
            gy(i - first(1) + 1_I4P, j - first(2) + 1_I4P, k - first(3) + 1_I4P) = g(2)
            gz(i - first(1) + 1_I4P, j - first(2) + 1_I4P, k - first(3) + 1_I4P) = g(3)
         enddo
      enddo
   enddo
   endsubroutine curvilinear_gradient

   pure subroutine curvilinear_gradient_comp(block, null_axis, f, f_lo, low, high, first, last, comp, out_c)
   !< Compute a single physical derivative component `comp` (1=x, 2=y, 3=z) on a curvilinear block.
   type(mesh_block), intent(in)  :: block
   logical,          intent(in)  :: null_axis(3)
   real(R8P),        intent(in)  :: f(:,:,:)
   integer(I4P),     intent(in)  :: f_lo(3), low(3), high(3), first(3), last(3), comp
   real(R8P),        intent(out) :: out_c(:,:,:)
   real(R8P), allocatable        :: gx(:,:,:), gy(:,:,:), gz(:,:,:)

   if (null_axis(comp)) then
      out_c = 0.0_R8P
      return
   endif
   allocate(gx(size(out_c, 1), size(out_c, 2), size(out_c, 3)))
   allocate(gy(size(out_c, 1), size(out_c, 2), size(out_c, 3)))
   allocate(gz(size(out_c, 1), size(out_c, 2), size(out_c, 3)))
   call curvilinear_gradient(block, null_axis, f, f_lo, low, high, first, last, gx, gy, gz)
   select case (comp)
   case (1_I4P)
      out_c = gx
   case (2_I4P)
      out_c = gy
   case default
      out_c = gz
   endselect
   endsubroutine curvilinear_gradient_comp

   pure subroutine idx_stencil(m, low, high, s, w)
   !< Second-order computational-space 1st-derivative stencil (`d/dxi` with unit index spacing).
   integer(I4P), intent(in)  :: m, low, high !< Index and available bounds.
   integer(I4P), intent(out) :: s(3)         !< Stencil indices.
   real(R8P),    intent(out) :: w(3)         !< Stencil weights.

   if (m > low .and. m < high) then
      s = [m - 1_I4P, m, m + 1_I4P]
      w = [-0.5_R8P, 0.0_R8P, 0.5_R8P]
   elseif (high - low >= 2_I4P) then
      if (m <= low) then
         s = [low, low + 1_I4P, low + 2_I4P]
         w = [-1.5_R8P, 2.0_R8P, -0.5_R8P]
      else
         s = [high - 2_I4P, high - 1_I4P, high]
         w = [0.5_R8P, -2.0_R8P, 1.5_R8P]
      endif
   elseif (high > low) then
      s = [low, high, m]
      w = [-1.0_R8P, 1.0_R8P, 0.0_R8P]
   else
      s = m
      w = 0.0_R8P
   endif
   endsubroutine idx_stencil

   pure subroutine solve_3x3(a, b, x, det)
   !< Solve 3x3 linear system `a * x = b`.
   real(R8P), intent(in)  :: a(3, 3), b(3)
   real(R8P), intent(out) :: x(3), det
   real(R8P)              :: c11, c12, c13, c21, c22, c23, c31, c32, c33

   c11 =  (a(2,2)*a(3,3) - a(2,3)*a(3,2))
   c12 = -(a(2,1)*a(3,3) - a(2,3)*a(3,1))
   c13 =  (a(2,1)*a(3,2) - a(2,2)*a(3,1))
   c21 = -(a(1,2)*a(3,3) - a(1,3)*a(3,2))
   c22 =  (a(1,1)*a(3,3) - a(1,3)*a(3,1))
   c23 = -(a(1,1)*a(3,2) - a(1,2)*a(3,1))
   c31 =  (a(1,2)*a(2,3) - a(1,3)*a(2,2))
   c32 = -(a(1,1)*a(2,3) - a(1,3)*a(2,1))
   c33 =  (a(1,1)*a(2,2) - a(1,2)*a(2,1))
   det = a(1,1)*c11 + a(1,2)*c12 + a(1,3)*c13
   if (abs(det) <= 1.0e-30_R8P) then
      x = ieee_value(1.0_R8P, ieee_quiet_nan)
      return
   endif
   x(1) = (c11*b(1) + c21*b(2) + c31*b(3)) / det
   x(2) = (c12*b(1) + c22*b(2) + c32*b(3)) / det
   x(3) = (c13*b(1) + c23*b(2) + c33*b(3)) / det
   endsubroutine solve_3x3

   pure subroutine stencil(block, axis, m, low, high, order, s, w)
   !< The three cells and weights of the derivative of `order` 1 or 2 at cell `m` along `axis`.
   type(mesh_block), intent(in)  :: block  !< Block.
   integer(I4P),     intent(in)  :: axis   !< Axis.
   integer(I4P),     intent(in)  :: m      !< Cell.
   integer(I4P),     intent(in)  :: low    !< First cell with a value.
   integer(I4P),     intent(in)  :: high   !< Last one.
   integer(I4P),     intent(in)  :: order  !< Order of the derivative.
   integer(I4P),     intent(out) :: s(3)   !< Cells.
   real(R8P),        intent(out) :: w(3)   !< Weights.
   logical                       :: sided  !< One-sided.
   real(R8P)                     :: h      !< Spacing.
   real(R8P)                     :: x(3)   !< Centres, from the cell's.
   integer(I4P)                  :: k      !< Counter.

   sided = m - 1_I4P < low .or. m + 1_I4P > high
   h = block%spacing(axis)
   if (.not. sided .and. block%kind /= BLOCK_RECTILINEAR) then
      s = [m - 1_I4P, m, m + 1_I4P]
      if (order == 1_I4P) then
         w = [-1.0_R8P, 0.0_R8P, 1.0_R8P] / (2.0_R8P * h)
      else
         w = [1.0_R8P, -2.0_R8P, 1.0_R8P] / h**2
      endif
      return
   endif
   if (high - low < 2_I4P) then
      s = m
      w = ieee_value(1.0_R8P, ieee_quiet_nan)
      if (high == low .or. order == 2_I4P) return
      s = [low, high, m]
      w = [-1.0_R8P, 1.0_R8P, 0.0_R8P] / (block%center(axis, high) - block%center(axis, low))
      return
   endif
   k = min(max(m - 1_I4P, low), high - 2_I4P)
   s = [k, k + 1_I4P, k + 2_I4P]
   do k = 1_I4P, 3_I4P
      x(k) = block%center(axis, s(k)) - block%center(axis, m)
   enddo
   if (order == 1_I4P) then
      w(1) = -(x(2) + x(3)) / ((x(1) - x(2)) * (x(1) - x(3)))
      w(2) = -(x(1) + x(3)) / ((x(2) - x(1)) * (x(2) - x(3)))
      w(3) = -(x(1) + x(2)) / ((x(3) - x(1)) * (x(3) - x(2)))
   else
      w(1) = 2.0_R8P / ((x(1) - x(2)) * (x(1) - x(3)))
      w(2) = 2.0_R8P / ((x(2) - x(1)) * (x(2) - x(3)))
      w(3) = 2.0_R8P / ((x(3) - x(1)) * (x(3) - x(2)))
   endif
   endsubroutine stencil

   subroutine slice_field(mesh, field, plane, normal, position, points, iostat, iomsg)
   !< The values on a plane of a field in memory, or of an expression of fields.
   type(mesh_object),             intent(in)           :: mesh       !< Mesh.
   character(len=*),              intent(in)           :: field      !< Field or expression.
   type(mesh_plane),              intent(inout)        :: plane      !< Plane, its values.
   integer(I4P),                  intent(in), optional :: normal     !< Axis normal to it.
   real(R8P),                     intent(in), optional :: position   !< Position along it.
   integer(I4P),                  intent(in), optional :: points     !< Most points along an axis.
   integer(I4P),                  intent(out)          :: iostat     !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg      !< What is wrong.
   type(field_expression)                              :: expression !< Compiled field.

   call plane%plan(mesh, normal, position, points, iostat, iomsg)
   if (iostat /= 0_I4P) return
   call expression%compile(field, mesh, iostat, iomsg)
   if (iostat /= 0_I4P) return
   call paint_plane(mesh, expression, plane, iostat, iomsg)
   endsubroutine slice_field

   subroutine line_field(mesh, field, line, from, to, points, iostat, iomsg)
   !< The values along a line of a field in memory, or of an expression of fields.
   type(mesh_object),             intent(in)           :: mesh       !< Mesh.
   character(len=*),              intent(in)           :: field      !< Field or expression.
   type(mesh_line),               intent(inout)        :: line       !< Line, its values.
   real(R8P),                     intent(in)           :: from(3)    !< First point.
   real(R8P),                     intent(in)           :: to(3)      !< Last point.
   integer(I4P),                  intent(in), optional :: points     !< Points.
   integer(I4P),                  intent(out)          :: iostat     !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg      !< What is wrong.
   type(field_expression)                              :: expression !< Compiled field.

   call line%plan(mesh, from, to, points, iostat, iomsg)
   if (iostat /= 0_I4P) return
   call expression%compile(field, mesh, iostat, iomsg)
   if (iostat /= 0_I4P) return
   call sample_line(mesh, expression, line, iostat, iomsg)
   endsubroutine line_field

   subroutine sample_line(mesh, expression, line, iostat, iomsg, host)
   !< Sample a compiled field along a line already planned using compact window-sized buffers.
   type(mesh_object),             intent(in)              :: mesh       !< Mesh.
   type(field_expression),        intent(inout)           :: expression !< Field.
   type(mesh_line),               intent(inout)           :: line       !< Line.
   integer(I4P),                  intent(out)             :: iostat     !< 0 on success.
   character(len=:), allocatable, intent(out)             :: iomsg      !< Error message.
   class(expression_host),        intent(inout), optional :: host       !< Interpreter.
   real(R8P), allocatable                                 :: v(:,:,:)   !< Windowed values.
   integer(I4P)                                           :: v_lo(3), layers(2,3), b !< Window origin, ghosts, block.

   iostat = 0_I4P
   iomsg = ''
   do b = 1_I4P, size(mesh%blocks, kind=I4P)
      if (.not. line%cut(b)) cycle
      call expression%on_block_window(mesh, b, line%window(mesh%blocks(b), b), v, v_lo, layers, iostat, iomsg, host)
      if (iostat /= 0_I4P) return
      call line%paint(mesh%blocks(b), b, v, layers, v_lo=v_lo)
   enddo
   endsubroutine sample_line

   subroutine paint_plane(mesh, expression, plane, iostat, iomsg, host)
   !< Paint a compiled field onto a plane using compact window-sized buffers, painting coarse blocks before fine ones.
   type(mesh_object),             intent(in)              :: mesh       !< Mesh.
   type(field_expression),        intent(inout)           :: expression !< Field.
   type(mesh_plane),              intent(inout)           :: plane      !< Plane.
   integer(I4P),                  intent(out)             :: iostat     !< 0 on success.
   character(len=:), allocatable, intent(out)             :: iomsg      !< Error message.
   class(expression_host),        intent(inout), optional :: host       !< Interpreter.
   real(R8P), allocatable                                 :: v(:,:,:)   !< Windowed values.
   integer(I4P)                                           :: v_lo(3), layers(2,3) !< Window origin, ghosts.
   integer(I4P), allocatable                              :: order(:)   !< Coarse-to-fine block order.
   integer(I4P)                                           :: nb, idx, b, pass !< Counters.

   iostat = 0_I4P
   iomsg = ''
   nb = size(mesh%blocks, kind=I4P)
   call sort_coarse_to_fine(mesh, order)
   do pass = 1_I4P, 2_I4P
      do idx = 1_I4P, nb
         b = order(idx)
         if (.not. plane%cut(b)) cycle
         if (plane%below(b) .neqv. pass == 1_I4P) cycle
         call expression%on_block_window(mesh, b, plane%window(mesh%blocks(b)), v, v_lo, layers, iostat, iomsg, host)
         if (iostat /= 0_I4P) return
         call plane%paint(mesh%blocks(b), v, layers, v_lo=v_lo)
      enddo
   enddo
   endsubroutine paint_plane

   pure subroutine sort_coarse_to_fine(mesh, order)
   !< Order blocks by decreasing minimum spacing (coarse first, fine last) so OverlappingAMR fine patches always win.
   type(mesh_object),         intent(in)  :: mesh     !< Mesh.
   integer(I4P), allocatable, intent(out) :: order(:) !< Block indices.
   integer(I4P)                           :: nb, i, j, key !< Counters.
   real(R8P)                              :: skey     !< Key spacing.

   nb = size(mesh%blocks, kind=I4P)
   allocate(order(nb))
   do i = 1_I4P, nb
      order(i) = i
   enddo
   ! Insertion sort (stable; O(nb) when already ordered by level)
   do i = 2_I4P, nb
      key = order(i)
      skey = minval(mesh%blocks(key)%spacing)
      j = i - 1_I4P
      do while (j >= 1_I4P)
         if (minval(mesh%blocks(order(j))%spacing) >= skey) exit
         order(j + 1_I4P) = order(j)
         j = j - 1_I4P
      enddo
      order(j + 1_I4P) = key
   enddo
   endsubroutine sort_coarse_to_fine

   pure subroutine last_operator(text, op, first, open, close)
   !< The last operator of `text` outside strings, `name(`.
   character(len=*), intent(in)  :: text  !< Text.
   integer(I4P),     intent(out) :: op    !< Operator.
   integer(I4P),     intent(out) :: first !< First character.
   integer(I4P),     intent(out) :: open  !< Opening parenthesis.
   integer(I4P),     intent(out) :: close !< Closing one.
   character(len=1)              :: quote !< Quote.
   integer(I4P)                  :: i, k, q, level !< Counters.

   op = 0_I4P ; first = 0_I4P ; open = 0_I4P ; close = 0_I4P
   quote = ' ' ; i = 1_I4P
   do while (i <= len(text))
      if (quote /= ' ') then
         if (text(i:i) == quote) quote = ' '
         i = i + 1_I4P
         cycle
      endif
      if (text(i:i) == '"' .or. text(i:i) == "'") quote = text(i:i)
      if (index(NAME_CHARS, text(i:i)) == 0) then
         i = i + 1_I4P
         cycle
      endif
      q = i
      do while (q < len(text))
         if (index(NAME_CHARS, text(q + 1:q + 1)) == 0) exit
         q = q + 1_I4P
      enddo
      do k = 1_I4P, size(OPERATORS, kind=I4P)
         if (text(i:q) /= trim(OPERATORS(k))) cycle
         level = q + verify(text(q + 1:)//'|', ' ')
         if (level > len(text)) cycle
         if (text(level:level) /= '(') cycle
         op = k ; first = i ; open = level
      enddo
      i = q + 1_I4P
   enddo
   if (op == 0_I4P) return
   level = 0_I4P
   do i = open, len(text, kind=I4P)
      if (quote /= ' ') then
         if (text(i:i) == quote) quote = ' '
         cycle
      endif
      select case (text(i:i))
      case ('"', "'")
         quote = text(i:i)
      case ('(')
         level = level + 1_I4P
      case (')')
         level = level - 1_I4P
         if (level == 0_I4P) then
            close = i
            return
         endif
      endselect
   enddo
   endsubroutine last_operator

   pure function is_name(text) result(yes)
   !< Whether `text` is a valid expression identifier.
   character(len=*), intent(in) :: text !< Text.
   logical                      :: yes  !< Valid identifier.

   yes = .false.
   if (len(text) == 0) return
   yes = index(LETTERS, text(1:1)) > 0 .and. verify(text, NAME_CHARS) == 0
   endfunction is_name

   pure subroutine fail(message, iostat, iomsg)
   !< Set an error.
   character(len=*),              intent(in)  :: message !< Message.
   integer(I4P),                  intent(out) :: iostat  !< 1.
   character(len=:), allocatable, intent(out) :: iomsg   !< Message.

   iostat = 1_I4P
   iomsg = message
   endsubroutine fail
endmodule foresight_mesh_fields
