!< foresight_expression_builtins, stack-code VM evaluator, time-cell parser and instruction helpers.
module foresight_expression_builtins
!< foresight_expression_builtins, stack-code VM evaluator (`eval_vm`), time-cell parser (`cells_time`),
!< `time()` evaluator (`eval_time_now`), and `push_instruction` extracted from `foresight_expression`.
use, intrinsic :: ieee_arithmetic, only : ieee_is_nan
use foresight_expression_ops
use foresight_mathlib, only : MATH_ARGS, MATH_FUNCTIONS
use foresight_time, only : civil_time, strftime, strptime
use penf, only : I4P, I8P, R8P

implicit none
private
public :: cells_time
public :: eval_time_now
public :: eval_vm
public :: push_instruction

contains
   pure function cells_time(cells, c, format) result(t)
   !< The time `format` reads from cell `c` on, the following cells joined by a blank as many times as the format has
   !< blanks; NaN if it does not match.
   type(name_object), intent(in) :: cells(:) !< Row cell texts.
   integer(I4P),      intent(in) :: c        !< First cell.
   character(len=*),  intent(in) :: format   !< Time format.
   real(R8P)                     :: t        !< Time [s].
   character(len=:), allocatable :: text     !< Joined cells.
   integer(I4P)                  :: k        !< Cell counter.
   integer(I4P)                  :: blanks   !< Blanks of the format.
   logical                       :: ok       !< Matched.

   blanks = 0_I4P
   do k = 1_I4P, len(format, kind=I4P)
      if (format(k:k) == ' ') blanks = blanks + 1_I4P
   enddo
   text = cells(c)%text
   do k = c + 1_I4P, min(c + blanks, size(cells, kind=I4P))
      text = text//' '//cells(k)%text
   enddo
   call strptime(format, text, t, ok)
   endfunction cells_time

   subroutine eval_time_now(arg, res)
   !< Evaluate `time(arg)` (UTC) into `res` (integer seconds, real seconds, or formatted string).
   type(value_object), intent(in)  :: arg
   type(value_object), intent(out) :: res
   integer(I4P)                    :: dt(8)
   real(R8P)                       :: now

   call date_and_time(values=dt)
   now = civil_time(int(dt(1), I8P), int(dt(2), I8P), int(dt(3), I8P), int(dt(5), I8P), int(dt(6), I8P), &
                    real(dt(7), R8P) + 0.001_R8P * real(dt(8), R8P)) - 60.0_R8P * real(dt(4), R8P)
   if (arg%is_string) then
      res = string_value(strftime(arg%s, now))
   elseif (arg%is_int) then
      res = int_value(floor(now, I8P))
   else
      res = value_object(r=now)
   endif
   endsubroutine eval_time_now

   pure subroutine push_instruction(list, item)
   !< Append `item` to `list` (an unallocated `list` is empty).
   type(instruction_object), allocatable, intent(inout) :: list(:)  !< List.
   type(instruction_object),              intent(in)    :: item     !< New item.
   type(instruction_object), allocatable                :: grown(:) !< List, one more.
   integer(I4P)                                         :: n        !< Items before the push.

   n = 0_I4P
   if (allocated(list)) n = size(list, kind=I4P)
   allocate(grown(n + 1_I4P))
   if (n > 0_I4P) grown(1_I4P:n) = list
   grown(n + 1_I4P) = item
   call move_alloc(grown, list)
   endsubroutine push_instruction

   recursive subroutine eval_vm(code, depth, is_recursive, degrees, lists, blocks, stores, row, point, top, defined, &
                                error, cells, heads, place, host)
   !< Run compiled stack code on a data row: `top` is the typed value, `defined` false if undefined; `error` the type
   !< error that made it undefined (`E_NONE` if none).
   type(instruction_object),          intent(in)            :: code(:)      !< Stack instructions.
   integer(I4P),                      intent(in)            :: depth        !< Required stack depth.
   logical,                           intent(in)            :: is_recursive !< Contains `OP_RECURSE`.
   logical,                           intent(in)            :: degrees      !< Trig angles in degrees.
   type(value_list),     allocatable, intent(in)            :: lists(:)     !< Runtime arrays/datablocks.
   type(name_object),    allocatable, intent(in)            :: blocks(:)    !< Function blocks called.
   type(name_object),    allocatable, intent(in)            :: stores(:)    !< Runtime variables.
   real(R8P),                         intent(in)            :: row(:)       !< Row cells.
   integer(I4P),                      intent(in)            :: point        !< Point number.
   type(value_object),                intent(out)           :: top          !< Value.
   logical,                           intent(out)           :: defined      !< Defined.
   integer(I4P),                      intent(out), optional :: error        !< Type error.
   type(name_object),                 intent(in),  optional :: cells(:)     !< Row cell texts.
   type(name_object),                 intent(in),  optional :: heads(:)     !< Header cell texts.
   integer(I4P),                      intent(in),  optional :: place(2)     !< Block and dataset indices.
   class(expression_host),            intent(inout), optional :: host       !< Interpreter host.
   type(value_object)                                       :: stack(max(1_I4P, depth))
   type(value_object)                                       :: result
   integer(I8P)                                             :: c
   integer(I4P)                                             :: pc, sp, n, err, fp, level, calls, mode
   integer(I4P)                                             :: back(3, merge(MAX_CALLS, 0_I4P, is_recursive))
   character(len=:), allocatable                            :: message
   integer(I8P)                                             :: seeds(2)
   real(R8P)                                                :: packed, vq(3), vval
   logical                                                  :: ok, found, is_set

   top = value_object()
   defined = .false.
   mode = OVERFLOW_FLOAT
   seeds = 1234567890_I8P
   if (present(host)) then
      mode = host%overflow_mode
      seeds = host%rand_seeds
   endif
   fp = 0_I4P ; level = 0_I4P ; calls = 0_I4P
   if (present(error)) error = E_NONE
   err = E_NONE ; sp = 0_I4P ; pc = 1_I4P ; ok = .true.

   do while (pc <= size(code, kind=I4P))
      associate(instruction => code(pc))
         pc = pc + 1_I4P
         n = operands(instruction%op, int(instruction%v%i, I4P))
         if (n > 0_I4P) then
            if (any(stack(sp - n + 1_I4P:sp)%is_undef)) then
               if (present(error)) error = E_UNINIT
               return
            endif
         endif
         select case (instruction%op)
         case (OP_CONSTANT)
            sp = sp + 1_I4P
            stack(sp) = instruction%v
         case (OP_COLUMN)
            sp = sp + 1_I4P
            call column(int(instruction%arg, I8P), stack(sp), ok)
         case (OP_COLUMN_NAMED)
            sp = sp + 1_I4P
            call column(int(NO_COLUMN, I8P), stack(sp), ok)
         case (OP_COLUMN_OF)
            c = -1_I8P
            if (stack(sp)%is_string) call numeric(stack(sp), ok, err)
            if (.not. ok) then
               c = -1_I8P
            elseif (stack(sp)%is_int) then
               c = stack(sp)%i
            elseif (abs(stack(sp)%r) < INT_LIMIT) then
               c = int(stack(sp)%r, I8P)
            endif
            call column(c, stack(sp), ok)
         case (OP_STRCOL)
            call column_text(stack(sp), ok)
         case (OP_COLUMNHEAD)
            call header_text(stack(sp), ok, err)
         case (OP_TIMECOLUMN)
            call time_cell(stack(sp - 1_I4P), stack(sp), ok, err)
            sp = sp - 1_I4P
         case (OP_NEGATE)
            if (stack(sp)%is_string) call numeric(stack(sp), ok, err)
            if (.not. ok) then
               continue
            elseif (stack(sp)%is_int .and. stack(sp)%i /= LEAST) then
               stack(sp)%i = -stack(sp)%i
            else
               result = value_object(r=-real_of(stack(sp)))
               result%im = -stack(sp)%im
               stack(sp) = result
            endif
         case (OP_NOT)
            call condition(stack(sp), ok, err)
            if (ok) stack(sp) = logical_value(.not. truth(stack(sp)))
         case (OP_TRUTH)
            call condition(stack(sp), ok, err)
            if (ok) stack(sp) = logical_value(truth(stack(sp)))
         case (OP_ADD:OP_NE)
            if (stack(sp - 1_I4P)%is_string) call numeric(stack(sp - 1_I4P), ok, err)
            if (stack(sp)%is_string .and. ok) call numeric(stack(sp), ok, err)
            if (ok) call binary(instruction%op, stack(sp - 1_I4P), stack(sp), result, ok, mode)
            if (degrees .and. instruction%op == OP_ATAN2 .and. ok) result%r = result%r * (180.0_R8P / PI)
            sp = sp - 1_I4P
            stack(sp) = result
         case (OP_BAND:OP_SHR)
            call bitwise(instruction%op, stack(sp - 1_I4P), stack(sp), result, ok, err)
            sp = sp - 1_I4P
            stack(sp) = result
         case (OP_BNOT)
            if (stack(sp)%is_int .and. .not. stack(sp)%is_string) then
               stack(sp)%i = not(stack(sp)%i)
            else
               ok = .false.
               err = E_BITWISE
            endif
         case (OP_CONCAT:OP_STRNE)
            call string_binary(instruction%op, stack(sp - 1_I4P), stack(sp), result, ok, err)
            sp = sp - 1_I4P
            stack(sp) = result
         case (OP_SUBSTRING)
            call substring(stack(sp - 2_I4P), stack(sp - 1_I4P), stack(sp), result, ok, err)
            sp = sp - 2_I4P
            stack(sp) = result
         case (OP_CALL)
            n = int(instruction%v%i, I4P)
            call string_function(instruction%arg, stack(sp - n + 1_I4P:sp), result, ok, err)
            sp = sp - n + 1_I4P
            stack(sp) = result
         case (OP_FUNCTION)
            if (stack(sp)%is_string) call numeric(stack(sp), ok, err)
            if (.not. ok) then
               continue
            elseif (degrees) then
               call unary_degrees(instruction%arg, stack(sp), result, ok, mode)
            else
               call unary(instruction%arg, stack(sp), result, ok, mode)
            endif
            stack(sp) = result
         case (OP_JUMP)
            pc = instruction%arg
         case (OP_JUMP_UNLESS)
            call condition(stack(sp), ok, err)
            if (.not. ok) then
               continue
            elseif (.not. truth(stack(sp))) then
               pc = instruction%arg
            endif
            sp = sp - 1_I4P
         case (OP_AND_JUMP)
            call condition(stack(sp), ok, err)
            if (.not. ok) then
               continue
            elseif (.not. truth(stack(sp))) then
               stack(sp) = logical_value(.false.)
               pc = instruction%arg
            else
               sp = sp - 1_I4P
            endif
         case (OP_OR_JUMP)
            call condition(stack(sp), ok, err)
            if (.not. ok) then
               continue
            elseif (truth(stack(sp))) then
               stack(sp) = logical_value(.true.)
               pc = instruction%arg
            else
               sp = sp - 1_I4P
            endif
         case (OP_ELEMENT)
            associate(list => lists(instruction%arg))
               call index_of(stack(sp), c, ok)
               if (.not. ok) then
                  err = E_NONNUMERIC
               elseif (c < 1_I8P .or. c > size(list%items, kind=I8P)) then
                  ok = .false.
                  err = E_INDEX
               elseif (.not. list%set(c)) then
                  stack(sp) = undefined_value()
               else
                  stack(sp) = list%items(c)
               endif
            endassociate
         case (OP_LOAD)
            sp = sp + 1_I4P
            stack(sp) = stack(fp + instruction%arg)
         case (OP_RECURSE)
            if (level + instruction%calls > MAX_CALLS) then
               ok = .false.
               err = E_DEPTH
            else
               calls = calls + 1_I4P
               back(:, calls) = [pc, fp, level]
               fp = sp - int(instruction%v%i, I4P)
               level = level + instruction%calls
               pc = instruction%arg
            endif
         case (OP_DEPTH)
            if (level + instruction%calls > MAX_CALLS) then
               ok = .false.
               err = E_DEPTH
            endif
         case (OP_RETURN)
            stack(fp + 1_I4P) = stack(sp)
            sp = fp + 1_I4P
            pc = back(1, calls)
            fp = back(2, calls)
            level = back(3, calls)
            calls = calls - 1_I4P
         case (OP_STOP)
            exit
         case (OP_RAND)
            call random_next(stack(sp), seeds, ok, err)
            if (present(host)) host%rand_seeds = seeds
         case (OP_SPECIAL)
            n = MATH_ARGS(instruction%arg)
            if (MATH_FUNCTIONS(instruction%arg) == 'palette' .and. present(host)) then
               if (stack(sp)%is_string) call numeric(stack(sp), ok, err)
               if (ok) then
                  call host%host_palette(real_of(stack(sp)), packed)
                  stack(sp) = int_value(int(packed, I8P))
               endif
            else
               call special(instruction%arg, stack(sp - n + 1_I4P:sp), result, ok, err)
               sp = sp - n + 1_I4P
               stack(sp) = result
            endif
         case (OP_BLOCK)
            n = int(instruction%v%i, I4P)
            if (.not. present(host)) then
               ok = .false.
               err = E_BLOCK
            else
               call host%host_block(blocks(instruction%arg)%text, stack(sp - n + 1_I4P:sp), result, ok, message)
               if (.not. ok .and. len(message) > 0) then
                  err = E_BLOCK
                  host%block_message = message
               elseif (.not. ok) then
                  ok = .true.
                  result = undefined_value()
               endif
               sp = sp - n + 1_I4P
               stack(sp) = result
            endif
         case (OP_COLLAPSE)
            stack(sp - instruction%arg) = stack(sp)
            sp = sp - instruction%arg
         case (OP_ASSIGN)
            if (present(host)) call host%host_store(stores(instruction%arg)%text, stack(sp))
         case (OP_VOXEL)
            if (stack(sp - 2_I4P)%is_string) call numeric(stack(sp - 2_I4P), ok, err)
            if (stack(sp - 1_I4P)%is_string .and. ok) call numeric(stack(sp - 1_I4P), ok, err)
            if (stack(sp)%is_string .and. ok) call numeric(stack(sp), ok, err)
            if (ok) then
               vq = [real_of(stack(sp - 2_I4P)), real_of(stack(sp - 1_I4P)), real_of(stack(sp))]
               found = .false. ; vval = 0.0_R8P
               if (present(host)) call host%host_voxel(vq, vval, found)
               if (.not. found) then
                  ok = .false.
                  err = E_NOVOXEL
               endif
            endif
            sp = sp - 2_I4P
            if (ok) stack(sp) = value_object(r=vval)
         case (OP_FETCH_ELEMENT)
            call index_of(stack(sp), c, ok)
            if (.not. ok) then
               err = E_NONNUMERIC
            else
               is_set = .false.
               if (present(host)) call host%host_element_fetch(stores(instruction%arg)%text, c, stack(sp), ok, is_set)
               if (.not. ok) then
                  err = E_INDEX
               elseif (.not. is_set) then
                  stack(sp) = undefined_value()
               endif
            endif
         case (OP_ASSIGN_ELEMENT)
            call index_of(stack(sp - 1_I4P), c, ok)
            if (.not. ok) then
               err = E_NONNUMERIC
            else
               if (present(host)) call host%host_element_store(stores(instruction%arg)%text, c, stack(sp), ok)
               if (.not. ok) err = E_INDEX
            endif
            if (ok) then
               stack(sp - 1_I4P) = stack(sp)
               sp = sp - 1_I4P
            endif
         case (OP_FETCH)
            sp = sp + 1_I4P
            found = .false.
            if (present(host)) call host%host_fetch(stores(instruction%arg)%text, stack(sp), found)
            if (.not. found) then
               stack(sp) = instruction%v
               if (instruction%calls == 0_I4P) then
                  ok = .false.
                  err = E_NOVAR
               endif
            endif
         endselect
      endassociate
      if (.not. ok) then
         if (present(error)) error = err
         return
      endif
   enddo
   if (sp == 1_I4P) then
      top = stack(1)
      defined = .not. top%is_undef
      if (top%is_undef .and. present(error)) error = E_UNDEF
   endif
   contains
      pure subroutine column(c, value, ok)
      integer(I8P),       intent(in)    :: c
      type(value_object), intent(out)   :: value
      logical,            intent(inout) :: ok

      value = value_object()
      if (c == 0_I8P) then
         value%r = real(point, R8P)
      elseif (c >= 1_I8P .and. c <= size(row, kind=I8P)) then
         value%r = row(c)
         if (ieee_is_nan(value%r)) ok = .false.
      elseif ((c == -1_I8P .or. c == -2_I8P) .and. present(place)) then
         value = int_value(int(place(-c), I8P))
      else
         ok = .false.
      endif
      endsubroutine column

      pure subroutine column_text(value, ok)
      type(value_object), intent(inout) :: value
      logical,            intent(inout) :: ok
      integer(I8P)                      :: c
      integer(I4P)                      :: k

      c = -1_I8P
      if (value%is_string) then
         if (present(heads)) then
            do k = 1_I4P, size(heads, kind=I4P)
               if (heads(k)%text == value%s) then
                  c = k ; exit
               endif
            enddo
         endif
      elseif (value%is_int) then
         c = value%i
      elseif (abs(value%r) < INT_LIMIT) then
         c = int(value%r, I8P)
      endif
      ok = present(cells)
      if (ok) ok = c >= 1_I8P .and. c <= size(cells, kind=I8P)
      if (ok) value = string_value(cells(c)%text)
      endsubroutine column_text

      pure subroutine time_cell(value, format, ok, err)
      type(value_object), intent(inout) :: value
      type(value_object), intent(in)    :: format
      logical,            intent(inout) :: ok
      integer(I4P),       intent(inout) :: err
      integer(I8P)                      :: c
      real(R8P)                         :: t

      c = -1_I8P
      if (.not. format%is_string) then
         ok = .false. ; err = E_NOTSTRING ; return
      endif
      if (value%is_string) call numeric(value, ok, err)
      if (.not. ok) return
      if (value%is_int) then
         c = value%i
      elseif (abs(value%r) < INT_LIMIT) then
         c = int(value%r, I8P)
      endif
      ok = present(cells)
      if (ok) ok = c >= 1_I8P .and. c <= size(cells, kind=I8P)
      if (.not. ok) return
      t = cells_time(cells, int(c, I4P), format%s)
      ok = .not. ieee_is_nan(t)
      if (ok) value = value_object(r=t)
      endsubroutine time_cell

      pure subroutine header_text(value, ok, err)
      type(value_object), intent(inout) :: value
      logical,            intent(inout) :: ok
      integer(I4P),       intent(inout) :: err
      integer(I8P)                      :: c

      c = -1_I8P
      if (value%is_string) call numeric(value, ok, err)
      if (.not. ok) return
      if (value%is_int) then
         c = value%i
      elseif (abs(value%r) < INT_LIMIT) then
         c = int(value%r, I8P)
      endif
      ok = present(heads)
      if (ok) ok = c >= 1_I8P .and. c <= size(heads, kind=I8P)
      if (ok) value = string_value(heads(c)%text)
      endsubroutine header_text
   endsubroutine eval_vm
endmodule foresight_expression_builtins
