!< foresight_expression, arithmetic expressions of gnuplot `using` fields and plotted functions.
module foresight_expression
!< foresight_expression, arithmetic expressions of gnuplot `using` fields and plotted functions.
!<
!< An expression such as `($2*1e3)` or `($3 > 0 ? log10($3) : 1/0)` is compiled once into stack code and evaluated on
!< each data row; compiled with a dummy variable, `sin(x)/x` is a function evaluated at sample abscissae (`value_at`),
!< where columns are errors. The semantics are gnuplot's:
!<
!< - operators, loosest first: `?:`, `||`, `&&`, `== !=`, `< <= > >=`, `+ -`, `* / %`, unary `- + !`, `**` (right
!<   associative, so `-2**2` is -4 and `2**3**2` is 512); `&&`, `||` and `?:` evaluate only what they need;
!< - operands: numbers, `$N` and `column(N)` (column N of the row, 0 is the point number), `column("name")` (the column
!<   of that header, see `resolve`), `pi`, and the functions
!<   `abs acos asin atan atan2 ceil cos cosh exp floor int log log10 sgn sin sinh sqrt tan tanh`, and gnuplot's special
!<   functions of foresight_mathlib (`erf`, `gamma`, `igamma`, `besj0`, `lambertw`, ...);
!< - with a `symbols_object`, user variables (`a = 2`: their value when the expression is compiled, integer or real)
!<   and user functions (`f(x, y) = ...`: compiled inline where called, the arguments read from their stack slots; a
!<   call of a function already being compiled, a recursion, jumps to a copy of its body compiled once after the main
!<   code, run on a call stack: past 251 nested calls, gnuplot's `recursion depth limit exceeded`), as gnuplot's
!<   `a = 2` and `f(x) = a*sin(x)`;
!< - integer constants are integers: `1/2` is 0, `-5/2` is -2, `7/2.` is 3.5; an integer overflow gives a real;
!<   columns are real; `floor`, `ceil`, `int`, `sgn`, comparisons and logical operators give integers; an integer
!<   overflow of `+`, `-`, `*` and `**` follows the host's `overflow_mode` (gnuplot `set|unset overflow`):
!<   a real (default), wrapped (`+` and `-` only, `unset overflow`), NaN or undefined;
!< - a missing cell, a division by zero, a domain error (`sqrt(-1)`, `log(0)`) or an overflow make the whole value
!<   undefined: NaN, a gap in the plot, as gnuplot's `1/0`;
!< - compiled with `degrees` (gnuplot `set angles degrees`), `sin`, `cos`, `tan` take degrees and `asin`, `acos`,
!<   `atan`, `atan2` return them.
!<
!< Strings, as gnuplot's: literals in double quotes (`\t`, `\n`, `\"`, `\\` escapes) or single quotes (literal), string
!< user variables and functions; `a . b` joins (`b` a string or an integer), `eq` and `ne` compare, `s[i:j]` is a
!< substring (1-based, ends clamped, `*` or nothing for an open end); `sprintf` (C conversions, from the exact binary
!< value), `gprintf`, `strlen`, `substr`, `strstrt`, `words`, `word`, `trim`; `value("name")`, `exists("name")`
!< (quoted names only). Arrays (`symbols_object%declare_array`): `A[i]` an element (an index known now resolved now,
!< else on each row), `|A|` the size, `index(A, value)`; datablocks (string variables named `$NAME`): `$NAME[i]` a
!< line, `|$NAME|` their number; gnuplot 6.0's `split(s [, sep])` (an array: assigned, printed, sized `|split(s)|`, in
!< `index` and `join`) and `join(A, sep)`, their arguments known when compiled. Arithmetic and `==` read a string's leading number (`"3" + 1` is 4); a string as a condition,
!< or where a number cannot be read, is an error of a constant expression and a gap on a data row.
!<
!< Complex numbers, as gnuplot's: constants `{re, im}` and `I` (`{0,1}`); `+ - * / **` (gnuplot's formulas: powers in
!< polar form, a negative base with a fractional exponent complex), `abs`, `arg`, `real`, `imag`, `conj`, `sqrt`,
!< `exp`, `log`, `log10` (of negative reals too), `sin`, `cos`, `tan`, `sinh`, `cosh`, `tanh`, `asin`, `acos`, `atan`,
!< `asinh`, `acosh`, `atanh` (asin, acos off [-1:1] and acosh below 1 too); comparisons `<`... of the real
!< parts, `==` `!=` of both; a plotted value whose imaginary part exceeds 1e-8 is undefined (gnuplot's `set zero`); the
!< other functions of a complex argument are undefined.
!<
!< Accepted beyond gnuplot: `%` and the logical operators on reals (gnuplot rejects them), and overflows give a gap
!< where gnuplot stops the plot. Every floating point operation is checked beforehand, so evaluation never raises an
!< IEEE invalid, division by zero or overflow exception.
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite, ieee_is_nan, ieee_positive_inf, ieee_quiet_nan, &
                                          ieee_value
use, intrinsic :: iso_fortran_env, only : output_unit
use foresight_format, only : c_integer, c_real, c_string, decimal_of, format_check, format_decimal, format_value, &
                             gnuplot_real, int_str, real_from_decimal
use foresight_cerf, only : cerf_cdawson, cerf_cerf, cerf_w
use foresight_complexfun, only : cf_igamma, cf_lambertw, cf_lngamma, cf_sign, cf_zeta
use foresight_mathlib, only : MATH_ARGS, MATH_FUNCTIONS, math_function, math_order
use foresight_sys, only : command_output
use foresight_palette, only : gnuplot_color
use foresight_tokens, only : gnuplot_escape, UNAME_CHARS, UNAME_START
use foresight_time, only : civil_time, strftime, strptime
use penf, only : I4P, I8P, R8P

use foresight_expression_ops

implicit none
private
public :: expression_object
public :: list_text
public :: name_object
public :: saved_array
public :: saved_variable
public :: symbols_object
public :: value_list
public :: value_object
public :: expression_host
public :: push
public :: OVERFLOW_IGNORE
public :: OVERFLOW_FLOAT
public :: OVERFLOW_UNDEFINED
public :: OVERFLOW_NAN

interface push
   module procedure push_variable
   module procedure push_function
   module procedure push_expression
   module procedure push_instruction
   module procedure push_array
endinterface push


type :: instruction_object
   !< Stack code instruction.
   integer(I4P)       :: op  = OP_CONSTANT !< Operation code.
   integer(I4P)       :: arg = 0_I4P       !< Column, function or jump target.
   type(value_object) :: v                 !< Constant.
   integer(I4P)       :: calls = 0_I4P     !< OP_RECURSE: the nested calls it adds (the inline ones it is inside).
endtype instruction_object


type :: frame_object
   !< A user function being compiled inline: its parameters read the stack slots from `base`.
   character(len=:), allocatable :: name      !< Function name.
   type(name_object), allocatable :: params(:) !< Parameter names.
   integer(I4P)                  :: base = 1_I4P !< Stack slot of the first argument.
endtype frame_object

type :: user_variable
   !< User variable, gnuplot `a = 2`.
   character(len=:), allocatable :: name !< Name.
   type(value_object)            :: v    !< Value, integer or real.
   logical                       :: block = .false. !< A function block, `function $f << EOF` (its body the value).
endtype user_variable

type :: user_function
   !< User function, gnuplot `f(x, y) = ...`.
   character(len=:), allocatable  :: name      !< Name.
   type(name_object), allocatable :: params(:) !< Parameter names.
   character(len=:), allocatable  :: body      !< Body text.
endtype user_function

type :: saved_variable
   !< A variable's state, kept to be restored: the variable of a `do for` loop is local to the loop, as gnuplot's.
   character(len=:), allocatable, private :: name           !< Name.
   logical,                       private :: found = .false. !< It existed.
   type(value_object),            private :: v              !< Its value.
endtype saved_variable


type :: user_array
   !< User array, gnuplot `array A[N]`: elements of any type, some possibly without a value.
   character(len=:), allocatable :: name !< Name.
   type(value_list)              :: list !< Elements.
endtype user_array

type :: saved_array
   !< An array's state, kept to be restored: `call` sets ARGV and restores it after the script.
   type(user_array), private :: a              !< The array.
   logical,          private :: found = .false. !< It existed.
endtype saved_array

type :: symbols_object
   !< User variables and functions of a script, gnuplot's: `a = 2` stores the value now (integer or real), `f(x) = a*x`
   !< stores the text, compiled inline where it is called, so its variables take their values at that moment (plot
   !< time); recursive functions run on a call stack.
   type(user_variable), allocatable, private :: variables(:) !< Variables.
   type(user_function), allocatable, private :: functions(:) !< Functions.
   type(user_array),    allocatable, private :: arrays(:)    !< Arrays, gnuplot `array A[N]`.
   character(len=:),    allocatable          :: timefmt      !< Time format of `timecolumn(N)` (gnuplot `set timefmt`),
                                                             !< `%d/%m/%y,%H:%M` if unallocated.
   type(name_object),   allocatable, private :: assigned(:)  !< Variables a user function body assigns (`f(x) = (a = x,
                                                             !< a)`): read at run time wherever compiled.
   contains
      procedure, pass(self) :: assign   !< `name = expression`.
      procedure, pass(self) :: put      !< Set a variable to a typed value (an assignment run by an expression).
      procedure, pass(self) :: get      !< Typed value of a variable.
      procedure, pass(self) :: assign_element !< `name[index] = expression`.
      procedure, pass(self) :: set_element    !< Set an array element to a typed value.
      procedure, pass(self) :: get_element    !< Typed value of an array element.
      procedure, pass(self) :: learn_assigned !< Read the variables an expression assigns at run time from now on.
      procedure, pass(self) :: evaluate_constant !< Typed value of a constant expression.
      procedure, pass(self) :: array_data !< An array as the lines of a data file (index and value).
      procedure, pass(self) :: array_text !< An array as gnuplot's `print` shows it.
      procedure, pass(self) :: array_value !< An array or a slice `A[i:j]` given as text.
      procedure, pass(self) :: store_array !< Set an array to elements.
      procedure, pass(self) :: declare_array !< `array name[N] [= [...]]`, `array name = [...]`.
      procedure, pass(self) :: is_array !< Whether a name is an array.
      procedure, pass(self) :: defined  !< Whether a name is a variable, an array or `pi`, `NaN`.
      procedure, pass(self) :: datablock_names !< Names of the datablocks.
      procedure, pass(self) :: array_size !< Size of an array.
      procedure, pass(self) :: set_array !< Set an array to strings (ARGV).
      procedure, pass(self) :: clear    !< Forget every symbol.
      procedure, pass(self) :: constant !< Value of a constant expression.
      procedure, pass(self) :: define   !< `name(params) = body`.
      procedure, pass(self) :: value_of !< Value of a variable.
      procedure, pass(self) :: set_value !< Set a variable to a number.
      procedure, pass(self) :: set_string !< Set a variable to a string.
      procedure, pass(self) :: define_block !< Define a function block.
      procedure, pass(self) :: is_block   !< Whether a name is a function block.
      procedure, pass(self) :: save_variable !< Keep a variable's state.
      procedure, pass(self) :: save_array !< Keep an array's state.
      procedure, pass(self) :: restore_array !< Restore a kept array's state.
      procedure, pass(self) :: restore  !< Restore a kept variable's state.
      procedure, pass(self) :: remove   !< Forget a variable.
      procedure, pass(self) :: remove_prefix !< Forget the variables whose name starts with a prefix.
      procedure, pass(self) :: string_of !< Value of a string variable.
      procedure, pass(self) :: text_of  !< Value of a constant expression as text.
      procedure, pass(self), private :: array_index    !< Index of an array, 0 if none.
      procedure, pass(self), private :: function_index !< Index of a function, 0 if none.
      procedure, pass(self), private :: store          !< Set a variable to a typed value.
      procedure, pass(self), private :: variable_index !< Index of a variable, 0 if none.
endtype symbols_object

type :: expression_object
   !< Compiled expression.
   character(len=:),         allocatable :: text          !< Source text.
   type(instruction_object), allocatable :: code(:)       !< Stack code.
   type(name_object),        allocatable :: names(:)      !< Column header names, `column("name")`.
   integer(I4P)                          :: depth = 0_I4P !< Stack size needed.
   logical                               :: recursive = .false. !< Calls of recursive functions (OP_RECURSE).
   logical                               :: degrees = .false. !< Angles of the trigonometric functions in degrees
                                                              !< (gnuplot `set angles degrees`), else radians.
   character(len=:),         allocatable :: timefmt       !< Time format of a time field (`set xdata time`): a plain
                                                          !< column then reads a time with it.
   type(value_list),         allocatable :: lists(:)      !< Arrays and datablocks indexed at run time (`A[$1]`).
   type(name_object),        allocatable :: blocks(:)     !< Function blocks called (OP_BLOCK).
   type(name_object),        allocatable :: stores(:)     !< User variables assigned or read at run time (OP_ASSIGN,
                                                          !< OP_FETCH).
   contains
      procedure, pass(self) :: compile      !< Compile an expression.
      procedure, pass(self) :: set_time     !< Read a plain column as a time.
      procedure, pass(self) :: evaluate     !< Value on a data row.
      procedure, pass(self) :: evaluate_text !< Text on a data row (a label).
      procedure, pass(self) :: table_cell   !< Text of a `plot with table` field on a data row.
      procedure, pass(self) :: uses_text    !< Whether the row cell texts are read.
      procedure, pass(self) :: first_column !< First data column read.
      procedure, pass(self) :: name_count   !< Number of column header names.
      procedure, pass(self) :: name_of      !< A column header name.
      procedure, pass(self) :: reads_column !< Whether a data column is read.
      procedure, pass(self) :: plain_column !< The data column of a plain column field, 0 if none.
      procedure, pass(self) :: resolve      !< Header names to column numbers.
      procedure, pass(self) :: set_column   !< Plain column.
      procedure, pass(self) :: set_name     !< Plain column of a header name.
      procedure, pass(self) :: value_at     !< Value of a function at its variable value.
endtype expression_object

contains
   subroutine compile(self, text, iostat, iomsg, variable, degrees, symbols, sampled)
   !< Compile `text`; on error `iostat` is not 0 and `iomsg` names the problem and its position.
   !<
   !< With `variable` (gnuplot's dummy `x`) the expression is a function of it, evaluated by `value_at`; columns are
   !< then errors. The variable is held as the only cell of the row `evaluate` receives. With `degrees` true the
   !< trigonometric functions work in degrees. With `symbols`, user variables are constants of their current values
   !< and user functions are compiled inline (the dummy variable wins over a user variable of its name, as gnuplot).
   !< With `sampled` (blank-separated names), each name reads the data column of its position, everywhere: gnuplot's
   !< sample variables of the `'+'` and `'++'` pseudo-files (`plot sample [t=0:1] '+' using (t):(t**2)`).
   class(expression_object),      intent(inout)        :: self     !< Expression.
   character(len=*),              intent(in)           :: text     !< Source text.
   integer(I4P),                  intent(out)          :: iostat   !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg    !< Error message.
   character(len=*),              intent(in), optional :: variable !< Dummy variable name, for a function.
   logical,                       intent(in), optional :: degrees  !< Angles in degrees.
   type(symbols_object),          intent(in), optional :: symbols  !< User variables and functions.
   character(len=*),              intent(in), optional :: sampled  !< Sample variables, columns 1, 2, ...

   call compile_expression(self, text, iostat, iomsg, variable=variable, degrees=degrees, symbols=symbols, &
                           sampled=sampled)
   endsubroutine compile

   subroutine compile_expression(self, text, iostat, iomsg, variable, degrees, symbols, frame_name, parameters, lenient, &
                                 sampled)
   !< `compile`, and the syntax check of a user function body: `parameters` of the function `frame_name` read the stack
   !< slots from 1, and with `lenient` unknown names and functions are accepted (resolved when called).
   !<
   !< Not recursive (nvfortran 26.9 -O2 then loops on a syntax error): the code it runs while compiling (`system`, the
   !< ends of a slice) calls no function block, so it is never entered again.
   class(expression_object),      intent(inout)        :: self       !< Expression.
   character(len=*),              intent(in)           :: text       !< Source text.
   integer(I4P),                  intent(out)          :: iostat     !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg      !< Error message.
   character(len=*),              intent(in), optional :: variable   !< Dummy variable name, for a function.
   logical,                       intent(in), optional :: degrees    !< Angles in degrees.
   type(symbols_object),          intent(in), optional :: symbols    !< User variables and functions.
   character(len=*),              intent(in), optional :: frame_name !< Function whose body `text` is.
   type(name_object),             intent(in), optional :: parameters(:) !< Its parameters.
   logical,                       intent(in), optional :: lenient    !< Unknown names accepted.
   character(len=*),              intent(in), optional :: sampled    !< Sample variables, columns 1, 2, ...
   character(len=:), allocatable                :: src     !< Text being read (a body while compiled inline).
   type(frame_object), allocatable              :: frames(:) !< User functions being compiled inline, innermost last.
   logical                                      :: loose   !< Unknown names accepted.
   integer(I4P), parameter                      :: T_END = 0_I4P      !< End of text.
   integer(I4P), parameter                      :: T_NUMBER = 1_I4P   !< Number.
   integer(I4P), parameter                      :: T_COLUMN = 2_I4P   !< `$N`.
   integer(I4P), parameter                      :: T_NAME = 3_I4P     !< Constant or function name.
   integer(I4P), parameter                      :: T_OPERATOR = 4_I4P !< Operator or punctuation.
   integer(I4P), parameter                      :: T_STRING = 5_I4P   !< Quoted string, quotes removed.
   character(len=:), allocatable                :: token   !< Current token text.
   type(value_object)                           :: number  !< Current number or column token value.
   integer(I4P)                                 :: kind    !< Current token kind.
   integer(I4P)                                 :: start   !< Current token start.
   integer(I4P)                                 :: pos     !< Next character.
   integer(I4P)                                 :: depth   !< Current stack depth.
   integer(I4P)                                 :: nesting !< Current recursion depth.
   integer(I4P)                                 :: guarded !< Inside operands run only if a condition holds (the right
                                                           !< one of `&&`, `||`, the branches of `?:`).
   type(name_object), allocatable               :: procs(:) !< Recursive functions called, compiled after the main code.
   integer(I4P), allocatable                    :: entries(:) !< Their first instructions.
   logical                                      :: in_procedure !< Compiling one of them.

   self%text = text
   if (allocated(self%code)) deallocate(self%code)
   allocate(self%code(0))
   if (allocated(self%names)) deallocate(self%names)
   allocate(self%names(0))
   if (allocated(self%lists)) deallocate(self%lists)
   if (allocated(self%blocks)) deallocate(self%blocks)
   allocate(self%blocks(0))
   if (allocated(self%stores)) deallocate(self%stores)
   allocate(self%stores(0))
   self%depth = 0_I4P
   self%recursive = .false.
   self%degrees = .false.
   if (present(degrees)) self%degrees = degrees
   iostat = 0_I4P
   iomsg = ''
   src = text
   pos = 1_I4P
   depth = 0_I4P
   nesting = 0_I4P
   guarded = 0_I4P
   loose = .false.
   if (present(lenient)) loose = lenient
   allocate(frames(0), procs(0), entries(0))
   in_procedure = .false.
   if (present(parameters)) then
      ! a body checked alone: the parameters on the stack
      call push_frame(frame_name, parameters, 1_I4P)
      depth = size(parameters, kind=I4P)
      self%depth = depth
   endif
   call next
   call parse_ternary
   if (iostat == 0_I4P .and. kind /= T_END) call syntax('unexpected "'//token//'"')
   if (iostat == 0_I4P .and. size(procs) > 0) call compile_procedures
   contains
      subroutine compile_procedures
      !< The bodies of the recursive functions the code calls, after the main code (and its OP_STOP), each once: its
      !< parameters read the slots from its frame, it ends by OP_RETURN; the stack then holds the main code's slots
      !< and MAX_CALLS frames of the deepest body.
      integer(I4P) :: p        !< Procedure counter.
      integer(I4P) :: k        !< Instruction or function index.
      integer(I4P) :: main     !< Stack slots of the main code.

      call emit(OP_STOP)
      main = self%depth
      self%depth = 0_I4P
      in_procedure = .true.
      p = 0_I4P
      do while (p < size(procs, kind=I4P) .and. iostat == 0_I4P)
         ! a body may call other recursive functions: procs grows while compiled
         p = p + 1_I4P
         k = symbols%function_index(procs(p)%text)
         entries = [entries, size(self%code, kind=I4P) + 1_I4P]
         associate(f => symbols%functions(k))
            deallocate(frames)
            allocate(frames(0))
            call push_frame(name=procs(p)%text, params=f%params, base=1_I4P)
            depth = size(f%params, kind=I4P)
            self%depth = max(self%depth, depth)
            src = f%body
            pos = 1_I4P
            call next
            call parse_ternary
            if (iostat == 0_I4P .and. kind /= T_END) call syntax('unexpected "'//token//'"')
            if (iostat /= 0_I4P) iomsg = 'in function '//procs(p)%text//': '//iomsg
            call pop_frame
         endassociate
         call emit(OP_RETURN)
      enddo
      do k = 1_I4P, size(self%code, kind=I4P)
         if (self%code(k)%op == OP_RECURSE) self%code(k)%arg = entries(self%code(k)%arg)
      enddo
      self%depth = main + MAX_CALLS * self%depth
      self%recursive = .true.
      endsubroutine compile_procedures

      subroutine block_call(name, nargs, at)
      !< `$f(args)`, a call of the function block `name` on the `nargs` arguments on the stack, run when evaluated.
      character(len=*), intent(in) :: name  !< Block name.
      integer(I4P),     intent(in) :: nargs !< Arguments.
      integer(I4P),     intent(in) :: at    !< Position.
      type(name_object)            :: item  !< Block name.
      logical                      :: known !< A function block.

      known = .false.
      if (present(symbols)) known = symbols%is_block(name)
      if (.not. known .and. .not. loose) then
         call syntax('Not a function block: '//name, at)
         return
      endif
      ! by components: nvfortran 26.9 miscompiles constructors of types with allocatable components
      item%text = name
      call push_name(self%blocks, item)
      call emit(OP_BLOCK, arg=size(self%blocks, kind=I4P), v=int_value(int(nargs, I8P)))
      endsubroutine block_call

      subroutine recurse_call(name, nargs, at)
      !< A call of the user function `name` being compiled (a recursion): OP_RECURSE to its body, compiled after the
      !< main code; it adds the inline calls it is inside, and itself, to the nested calls (gnuplot's depth).
      character(len=*), intent(in) :: name  !< Function name.
      integer(I4P),     intent(in) :: nargs !< Arguments given.
      integer(I4P),     intent(in) :: at    !< Position.
      integer(I4P)                 :: p     !< Procedure index.
      integer(I4P)                 :: n     !< Parameters.
      integer(I4P)                 :: k     !< Instruction index.
      type(name_object)            :: item  !< New procedure.

      n = size(symbols%functions(symbols%function_index(name))%params, kind=I4P)
      if (nargs /= n) then
         call syntax('function '//name//' requires '//trim(adjustl(int_text(n)))//' variable'// &
                     trim(merge('s', ' ', n /= 1_I4P)), at)
         return
      endif
      p = 0_I4P
      do k = 1_I4P, size(procs, kind=I4P)
         if (procs(k)%text == name) p = k
      enddo
      if (p == 0_I4P) then
         ! by components: nvfortran 26.9 miscompiles constructors of types with allocatable components
         item%text = name
         call push_name(procs, item)
         p = size(procs, kind=I4P)
      endif
      call emit(OP_RECURSE, arg=p, v=int_value(int(nargs, I8P)), k=k)
      ! the callee's depth: the inline calls around, in main code one more (no frame of its own there)
      self%code(k)%calls = size(frames, kind=I4P) + merge(0_I4P, 1_I4P, in_procedure)
      endsubroutine recurse_call

      subroutine syntax(message, at)
      !< Record the first syntax error, at the current token or at `at`.
      character(len=*), intent(in)           :: message !< Error.
      integer(I4P),     intent(in), optional :: at      !< Position.
      character(len=12)                      :: column  !< Position text.

      if (iostat /= 0_I4P) return
      iostat = 1_I4P
      ! the reader stops at an end: every parsing loop tests the token kind, so it ends whatever the optimizer keeps of
      ! iostat (nvfortran 26.9 -O2 loops forever on "0.3*sin(x/4)", x undefined, testing iostat alone)
      kind = T_END
      if (present(at)) then
         write(column, '(I0)') at
      else
         write(column, '(I0)') start
      endif
      iomsg = message//' at character '//trim(column)//' of "'//src//'"'
      endsubroutine syntax

      subroutine next
      !< Read the next token.
      character(len=*), parameter :: DIGITS = '0123456789'
      character(len=*), parameter :: LETTERS = UNAME_START
      integer(I4P)                :: n       !< Text length.
      integer(I4P)                :: ios     !< Conversion status.
      logical                     :: is_real !< Number with a point or an exponent.
      logical                     :: ok      !< Real conversion succeeded.
      character(len=1)            :: quote   !< Opening quote.

      if (iostat /= 0_I4P) then
         kind = T_END
         return
      endif
      n = len(src, kind=I4P)
      do while (pos <= n)
         if (src(pos:pos) /= ' ' .and. src(pos:pos) /= achar(9)) exit
         pos = pos + 1_I4P
      enddo
      start = pos
      if (pos > n) then
         kind = T_END
         token = 'end'
         return
      endif
      if (src(pos:pos) == '0' .and. next_is('xX', 1_I4P) .and. next_is('0123456789abcdefABCDEF', 2_I4P)) then
         ! a hexadecimal integer, gnuplot's 0xff (a real past the largest integer)
         kind = T_NUMBER
         pos = pos + 2_I4P
         call skip('0123456789abcdefABCDEF')
         token = src(start:pos - 1_I4P)
         call radix_number(token(3:), 16_I4P)
      elseif (scan(src(pos:pos), DIGITS) > 0 .or. (src(pos:pos) == '.' .and. next_is(DIGITS, 1_I4P))) then
         kind = T_NUMBER
         is_real = .false.
         call skip(DIGITS)
         if (next_is('.', 0_I4P)) then
            is_real = .true.
            pos = pos + 1_I4P
            call skip(DIGITS)
         endif
         if (next_is('eE', 0_I4P)) then
            is_real = .true.
            pos = pos + 1_I4P
            if (next_is('+-', 0_I4P)) pos = pos + 1_I4P
            if (.not. next_is(DIGITS, 0_I4P)) then
               call syntax('malformed number')
               return
            endif
            call skip(DIGITS)
         endif
         token = src(start:pos - 1_I4P)
         number = value_object()
         ios = 1_I4P
         if (.not. is_real .and. len(token) > 1 .and. token(1:1) == '0') then
            ! an octal integer, gnuplot's 017 (08 is 0 then an unexpected 8)
            if (verify(token, '01234567') > 0) then
               call syntax('unexpected "'//token(verify(token, '01234567'):)//'"', start + verify(token, '01234567') - 1)
               return
            endif
            call radix_number(token(2:), 8_I4P)
            return
         endif
         if (.not. is_real) then
            ! integers too large for I8P are reals, as in gnuplot
            read(token, *, iostat=ios) number%i
            number%is_int = ios == 0_I4P
         endif
         if (ios /= 0_I4P) then
            ! the token is a well formed number: only an overflow fails
            call real_from_decimal(token, number%r, ok)
            if (.not. ok) call syntax('number out of range')
         endif
      elseif (src(pos:pos) == '{') then
         ! a complex constant, gnuplot's {re, im}: two numbers
         kind = T_NUMBER
         call complex_constant
         token = src(start:min(pos - 1_I4P, n))
      elseif (src(pos:pos) == '$' .and. next_is(LETTERS, 1_I4P)) then
         ! a datablock name, `$DATA`
         kind = T_NAME
         pos = pos + 1_I4P
         call skip(LETTERS//DIGITS)
         token = src(start:pos - 1_I4P)
      elseif (src(pos:pos) == '$') then
         kind = T_COLUMN
         pos = pos + 1_I4P
         if (.not. next_is(DIGITS, 0_I4P)) then
            call syntax('"$" needs a column number')
            return
         endif
         call skip(DIGITS)
         token = src(start:pos - 1_I4P)
         number = value_object(is_int=.true.)
         read(token(2:), *, iostat=ios) number%i
         if (ios /= 0_I4P .or. number%i > huge(1_I4P)) call syntax('column number too large')
      elseif (src(pos:pos) == '"' .or. src(pos:pos) == "'") then
         ! single quotes literal, double quotes with gnuplot's escapes (gnuplot_escape)
         kind = T_STRING
         quote = src(pos:pos)
         token = ''
         pos = pos + 1_I4P
         do
            ! unterminated: the string ends with the text, as gnuplot's scanner closes it
            if (pos > n) exit
            ! a doubled single quote is a quote, as gnuplot's 'it''s'
            if (quote == "'" .and. src(pos:pos) == "'" .and. pos < n) then
               if (src(pos + 1_I4P:pos + 1_I4P) == "'") then
                  token = token//"'"
                  pos = pos + 2_I4P
                  cycle
               endif
            endif
            if (src(pos:pos) == quote) exit
            if (quote == '"' .and. src(pos:pos) == '\' .and. pos < n) then
               pos = pos + 1_I4P
               call gnuplot_escape(src, pos, token)
               cycle
            else
               token = token//src(pos:pos)
            endif
            pos = pos + 1_I4P
         enddo
         pos = pos + 1_I4P
      elseif (scan(src(pos:pos), LETTERS) > 0) then
         kind = T_NAME
         call skip(LETTERS//DIGITS)
         token = src(start:pos - 1_I4P)
      else
         kind = T_OPERATOR
         token = src(pos:min(pos + 1_I4P, n))
         select case (token)
         case ('**', '<=', '>=', '==', '!=', '&&', '||', '<<', '>>')
            pos = pos + 2_I4P
         case default
            token = src(pos:pos)
            pos = pos + 1_I4P
            select case (token)
            case ('+', '-', '*', '/', '%', '!', '<', '>', '?', ':', '(', ')', ',', '.', '[', ']', '|', '&', '^', '~', '=')
               ! `|` a bitwise or, and around an array or a datablock, `|A|`; `=` an assignment, `a = 2`
            case default
               call syntax('unexpected "'//token//'"')
            endselect
         endselect
      endif
      endsubroutine next

      subroutine complex_constant
      !< `number` from the complex constant at `pos` (`{`): `{re, im}`, each part a signed number; `pos` after `}`.
      real(R8P)    :: part(2) !< Real and imaginary parts.
      integer(I4P) :: p       !< Part counter.
      integer(I4P) :: first   !< Start of a number.
      logical      :: ok      !< Number read.

      pos = pos + 1_I4P
      do p = 1_I4P, 2_I4P
         call skip(' '//achar(9))
         first = pos
         if (next_is('+-', 0_I4P)) pos = pos + 1_I4P
         call skip('0123456789.')
         if (next_is('eE', 0_I4P)) then
            pos = pos + 1_I4P
            if (next_is('+-', 0_I4P)) pos = pos + 1_I4P
            call skip('0123456789')
         endif
         ok = pos > first
         if (ok) call real_from_decimal(src(first:pos - 1_I4P), part(p), ok)
         call skip(' '//achar(9))
         if (ok) ok = next_is(merge(',', '}', p == 1_I4P), 0_I4P)
         if (.not. ok) then
            call syntax('invalid complex constant', start)
            return
         endif
         pos = pos + 1_I4P
      enddo
      number = value_object(r=part(1))
      number%im = part(2)
      endsubroutine complex_constant

      subroutine radix_number(digits, radix)
      !< `number` from the `digits` of an integer in base `radix`, a real past the largest integer (gnuplot).
      character(len=*), intent(in) :: digits !< Digits.
      integer(I4P),     intent(in) :: radix  !< Base.
      integer(I4P)                 :: j      !< Digit counter.
      integer(I4P)                 :: d      !< Digit value.
      real(R8P)                    :: r      !< Value as a real.

      number = value_object(is_int=.true.)
      r = 0.0_R8P
      do j = 1_I4P, len(digits, kind=I4P)
         d = index('0123456789abcdef', digits(j:j), kind=I4P) - 1_I4P
         if (d < 0_I4P) d = index('0123456789ABCDEF', digits(j:j), kind=I4P) - 1_I4P
         r = r * radix + d
         if (number%is_int) then
            if (number%i > (MOST - d) / radix) then
               number%is_int = .false.
            else
               number%i = number%i * radix + d
            endif
         endif
      enddo
      if (.not. number%is_int) then
         number%i = 0_I8P
         number%r = r
      endif
      endsubroutine radix_number

      function next_is(set, offset) result(yes)
      !< Whether the character `offset` places after `pos` is in `set`.
      character(len=*), intent(in) :: set    !< Characters.
      integer(I4P),     intent(in) :: offset !< Offset from `pos`.
      logical                      :: yes    !< Character in `set`.

      yes = .false.
      if (pos + offset <= len(src)) yes = scan(src(pos + offset:pos + offset), set) > 0
      endfunction next_is

      subroutine skip(set)
      !< Advance `pos` over characters of `set`.
      character(len=*), intent(in) :: set !< Characters.

      do while (pos <= len(src))
         if (scan(src(pos:pos), set) == 0) exit
         pos = pos + 1_I4P
      enddo
      endsubroutine skip

      subroutine emit(op, arg, v, k)
      !< Append an instruction, tracking the stack depth; `k` is its index, for jump patching.
      integer(I4P),       intent(in)            :: op          !< Operation code.
      integer(I4P),       intent(in),  optional :: arg         !< Argument.
      type(value_object), intent(in),  optional :: v           !< Constant.
      integer(I4P),       intent(out), optional :: k           !< Instruction index.
      type(instruction_object)                  :: instruction !< New instruction.

      instruction%op = op
      if (present(arg)) instruction%arg = arg
      if (present(v)) instruction%v = v
      call push(self%code, instruction)
      if (present(k)) k = size(self%code, kind=I4P)
      select case (op)
      case (OP_CONSTANT, OP_COLUMN, OP_COLUMN_NAMED, OP_LOAD, OP_FETCH)
         depth = depth + 1_I4P
      case (OP_ADD:OP_NE, OP_CONCAT:OP_STRNE, OP_BAND:OP_SHR, OP_JUMP_UNLESS, OP_AND_JUMP, OP_OR_JUMP, OP_TIMECOLUMN)
         ! the conditional jumps pop on the path that falls through; timecolumn takes the column and the format
         depth = depth - 1_I4P
      case (OP_SUBSTRING, OP_VOXEL)
         depth = depth - 2_I4P
      case (OP_ASSIGN_ELEMENT)
         depth = depth - 1_I4P
      case (OP_CALL, OP_RECURSE, OP_BLOCK)
         depth = depth - (int(instruction%v%i, I4P) - 1_I4P)
      case (OP_SPECIAL)
         ! a special function of several arguments leaves one value (the depth places a user function's frame)
         depth = depth - (MATH_ARGS(instruction%arg) - 1_I4P)
      endselect
      self%depth = max(self%depth, depth)
      endsubroutine emit

      subroutine patch(k)
      !< Make jump `k` land on the next instruction.
      integer(I4P), intent(in) :: k !< Jump index.

      self%code(k)%arg = size(self%code, kind=I4P) + 1_I4P
      endsubroutine patch

      function accept(operator) result(yes)
      !< Consume the current token if it is `operator`.
      character(len=*), intent(in) :: operator !< Operator.
      logical                      :: yes      !< Consumed.

      yes = iostat == 0_I4P .and. kind == T_OPERATOR
      if (yes) yes = token == operator
      if (yes) call next
      endfunction accept

      subroutine expect(operator)
      !< Consume `operator` or fail.
      character(len=*), intent(in) :: operator !< Operator.

      if (.not. accept(operator)) call syntax('expected "'//operator//'", found "'//token//'"')
      endsubroutine expect

      recursive subroutine parse_ternary
      !< condition ? a : b, right associative.
      integer(I4P) :: skip_a !< Jump over `a`.
      integer(I4P) :: skip_b !< Jump over `b`.

      nesting = nesting + 1_I4P
      if (nesting > MAX_NESTING) call syntax('expression nested too deeply')
      if (iostat /= 0_I4P) return
      if (element_assignment_ahead()) then
         ! `name[i] = value`, an element of a user array set when run (gnuplot's `(A[$0+1] = $2)`); its value the value
         block
            character(len=:), allocatable :: name !< Array.

            name = token
            call next
            call next
            call parse_ternary
            call expect(']')
            call expect('=')
            if (iostat /= 0_I4P) return
            call parse_ternary
            call emit(OP_ASSIGN_ELEMENT, arg=store_slot(name))
         endblock
         nesting = nesting - 1_I4P
         return
      endif
      if (assignment_ahead()) then
         ! `name = value`, gnuplot's assignment operator (right associative, its value the value): stored when run
         block
            character(len=:), allocatable :: name !< Variable.
            integer(I4P)                  :: at   !< Its position.
            integer(I4P)                  :: slot !< Its run time slot.

            name = token
            at = start
            call next
            call next
            call check_name(name, iostat, iomsg)
            if (iostat /= 0_I4P) then
               iostat = 0_I4P
               call syntax(iomsg, at)
               return
            endif
            ! known before the value is compiled: `s = s + $2` reads the variable when run
            slot = store_slot(name)
            call parse_ternary
            call emit(OP_ASSIGN, arg=slot)
         endblock
         nesting = nesting - 1_I4P
         return
      endif
      call parse_binary(1_I4P)
      if (accept('?')) then
         guarded = guarded + 1_I4P
         call emit(OP_JUMP_UNLESS, k=skip_a)
         call parse_ternary
         call expect(':')
         call emit(OP_JUMP, k=skip_b)
         call patch(skip_a)
         depth = depth - 1_I4P ! `b` starts where `a` did
         call parse_ternary
         call patch(skip_b)
         guarded = guarded - 1_I4P
      endif
      nesting = nesting - 1_I4P
      endsubroutine parse_ternary

      function assignment_ahead() result(yes)
      !< Whether the current token is a name followed by `=` (not `==`): an assignment.
      logical      :: yes !< An assignment.
      integer(I4P) :: j   !< Character counter.

      yes = .false.
      if (kind /= T_NAME) return
      if (token(1:1) == '$') return
      j = pos
      do while (j <= len(src, kind=I4P))
         if (src(j:j) /= ' ' .and. src(j:j) /= achar(9)) exit
         j = j + 1_I4P
      enddo
      if (j > len(src, kind=I4P)) return
      if (src(j:j) /= '=') return
      yes = .true.
      if (j < len(src, kind=I4P)) yes = src(j + 1_I4P:j + 1_I4P) /= '='
      endfunction assignment_ahead

      function element_assignment_ahead() result(yes)
      !< Whether the current token is an array of `symbols` followed by `[...]` and `=` (not `==`): an element assigned.
      logical      :: yes   !< An element assignment.
      integer(I4P) :: j     !< Character counter.
      integer(I4P) :: level !< Bracket nesting.
      character    :: quote !< Open quote, blank if none.

      yes = .false.
      if (kind /= T_NAME .or. .not. present(symbols)) return
      if (token(1:1) == '$') return
      if (symbols%array_index(token) == 0_I4P) return
      yes = indexed_assignment_at(pos)
      endfunction element_assignment_ahead

      function indexed_assignment_at(from) result(yes)
      !< Whether `src` from `from` (after a name) is blanks, `[...]`, blanks and `=` (not `==`).
      integer(I4P), intent(in) :: from  !< Start.
      logical                  :: yes   !< `[...] =` follows.
      integer(I4P)             :: j     !< Character counter.
      integer(I4P)             :: level !< Bracket nesting.
      character                :: quote !< Open quote, blank if none.

      yes = .false.
      j = skip_blanks(from)
      if (j > len(src, kind=I4P)) return
      if (src(j:j) /= '[') return
      level = 0_I4P
      quote = ' '
      do while (j <= len(src, kind=I4P))
         if (quote /= ' ') then
            if (src(j:j) == quote) quote = ' '
         elseif (src(j:j) == '"' .or. src(j:j) == "'") then
            quote = src(j:j)
         elseif (src(j:j) == '[') then
            level = level + 1_I4P
         elseif (src(j:j) == ']') then
            level = level - 1_I4P
            if (level == 0_I4P) exit
         endif
         j = j + 1_I4P
      enddo
      if (j > len(src, kind=I4P)) return
      j = skip_blanks(j + 1_I4P)
      if (j > len(src, kind=I4P)) return
      if (src(j:j) /= '=') return
      yes = .true.
      if (j < len(src, kind=I4P)) yes = src(j + 1_I4P:j + 1_I4P) /= '='
      endfunction indexed_assignment_at

      function element_assigned(name) result(yes)
      !< Whether the expression assigns an element of the array `name` anywhere (`name[i] = v`, outside quotes): its
      !< elements are then read when run.
      character(len=*), intent(in) :: name  !< Array name.
      logical                      :: yes   !< An element assigned.
      integer(I4P)                 :: j     !< Character counter.
      integer(I4P)                 :: n     !< Name length.
      character                    :: quote !< Open quote, blank if none.

      yes = .false.
      n = len(name, kind=I4P)
      quote = ' '
      j = 1_I4P
      do while (j <= len(src, kind=I4P) - n + 1_I4P)
         if (quote /= ' ') then
            if (src(j:j) == quote) quote = ' '
         elseif (src(j:j) == '"' .or. src(j:j) == "'") then
            quote = src(j:j)
         elseif (src(j:j + n - 1_I4P) == name) then
            if (name_boundary(j - 1_I4P) .and. name_boundary(j + n)) then
               if (indexed_assignment_at(j + n)) then
                  yes = .true.
                  return
               endif
            endif
         endif
         j = j + 1_I4P
      enddo
      endfunction element_assigned

      function name_boundary(j) result(yes)
      !< Whether `src(j:j)` is not part of a name (or `j` is outside `src`).
      integer(I4P), intent(in) :: j   !< Position.
      logical                  :: yes !< Not a name character.

      yes = .true.
      if (j < 1_I4P .or. j > len(src, kind=I4P)) return
      yes = .not. (verify(src(j:j), UNAME_CHARS//'$') == 0)
      endfunction name_boundary

      function skip_blanks(from) result(j)
      !< The first character of `src` from `from` that is not a blank.
      integer(I4P), intent(in) :: from !< Start.
      integer(I4P)             :: j    !< Character counter.

      j = from
      do while (j <= len(src, kind=I4P))
         if (src(j:j) /= ' ' .and. src(j:j) /= achar(9)) exit
         j = j + 1_I4P
      enddo
      endfunction skip_blanks

      function store_slot(name) result(k)
      !< Index of `name` among the variables assigned or read at run time (`stores`), added if new.
      character(len=*), intent(in) :: name !< Variable.
      integer(I4P)                 :: k    !< Index.
      type(name_object)            :: item !< New name.

      do k = 1_I4P, size(self%stores, kind=I4P)
         if (self%stores(k)%text == name) return
      enddo
      ! by components: nvfortran 26.9 miscompiles constructors of types with allocatable components
      item%text = name
      call push_name(self%stores, item)
      k = size(self%stores, kind=I4P)
      endfunction store_slot

      function run_time_name(name) result(yes)
      !< Whether `name` is assigned by this expression so far, or by a user function body: read when run.
      character(len=*), intent(in) :: name !< Variable.
      logical                      :: yes  !< Read at run time.
      integer(I4P)                 :: k    !< Counter.

      yes = .false.
      do k = 1_I4P, size(self%stores, kind=I4P)
         if (self%stores(k)%text == name) yes = .true.
      enddo
      if (yes .or. .not. present(symbols)) return
      if (.not. allocated(symbols%assigned)) return
      do k = 1_I4P, size(symbols%assigned, kind=I4P)
         if (symbols%assigned(k)%text == name) yes = .true.
      enddo
      endfunction run_time_name

      recursive subroutine parse_binary(level)
      !< Left associative binary operators of `level` and tighter levels.
      integer(I4P), intent(in)      :: level    !< Level in `LEVELS`.
      character(len=:), allocatable :: operator !< Operator found.
      integer(I4P)                  :: k        !< Jump index.

      if (level > size(LEVELS, kind=I4P)) then
         call parse_unary
         return
      endif
      call parse_binary(level + 1_I4P)
      do while (iostat == 0_I4P .and. (kind == T_OPERATOR .or. kind == T_NAME))
         if (.not. in_level(token, level)) exit
         operator = token
         call next
         select case (operator)
         case ('||', '&&')
            if (operator == '||') then
               call emit(OP_OR_JUMP, k=k)
            else
               call emit(OP_AND_JUMP, k=k)
            endif
            guarded = guarded + 1_I4P
            call parse_binary(level + 1_I4P)
            guarded = guarded - 1_I4P
            call emit(OP_TRUTH)
            call patch(k)
         case default
            call parse_binary(level + 1_I4P)
            call emit(binary_code(operator))
         endselect
      enddo
      endsubroutine parse_binary

      recursive subroutine parse_unary
      !< Unary `-`, `+`, `!`, then powers.

      nesting = nesting + 1_I4P
      if (nesting > MAX_NESTING) call syntax('expression nested too deeply')
      if (iostat /= 0_I4P) return
      if (accept('-')) then
         call parse_unary
         call emit(OP_NEGATE)
      elseif (accept('+')) then
         call parse_unary
      elseif (accept('!')) then
         call parse_unary
         call emit(OP_NOT)
      elseif (accept('~')) then
         call parse_unary
         call emit(OP_BNOT)
      else
         call parse_power
      endif
      nesting = nesting - 1_I4P
      endsubroutine parse_unary

      recursive subroutine parse_power
      !< primary [** unary]: right associative, tighter than a unary minus on its left.

      call parse_primary
      do while (accept('['))
         call parse_substring
      enddo
      if (accept('**')) then
         call parse_unary
         call emit(OP_POWER)
      endif
      endsubroutine parse_power

      recursive subroutine parse_substring
      !< `[i:j]` after a string: either end may be `*` or nothing (the first or the last character).

      if (iostat /= 0_I4P) return
      if (kind == T_OPERATOR .and. token == ':') then
         call emit(OP_CONSTANT, v=int_value(1_I8P))
      elseif (accept('*')) then
         call emit(OP_CONSTANT, v=int_value(1_I8P))
      else
         call parse_ternary
      endif
      call expect(':')
      if (iostat /= 0_I4P) return
      if (kind == T_OPERATOR .and. token == ']') then
         call emit(OP_CONSTANT, v=int_value(MOST))
      elseif (accept('*')) then
         call emit(OP_CONSTANT, v=int_value(MOST))
      else
         call parse_ternary
      endif
      call expect(']')
      call emit(OP_SUBSTRING)
      endsubroutine parse_substring

      recursive subroutine parse_primary
      !< Number, column, constant, function call or parenthesized expression.
      character(len=:), allocatable :: name  !< Function name.
      integer(I4P)                  :: at    !< Name position.
      integer(I4P)                  :: nargs !< Arguments given.
      integer(I4P)                  :: f     !< Function index.
      integer(I4P)                  :: first !< First instruction of the arguments.

      if (iostat /= 0_I4P) return
      select case (kind)
      case (T_NUMBER)
         call emit(OP_CONSTANT, v=number)
         call next
      case (T_COLUMN)
         if (present(variable)) then
            call syntax('columns are only valid in using, not in a function')
            return
         endif
         call emit(OP_COLUMN, arg=int(number%i, I4P))
         call next
      case (T_NAME)
         name = token
         at = start
         call next
         if (iostat /= 0_I4P) return
         if (name == 'sum' .and. kind == T_OPERATOR .and. token == '[') then
            call sum_expression
            return
         endif
         if (.not. (kind == T_OPERATOR .and. token == '(')) then
            call name_value(name, at)
            return
         endif
         call next
         if (name == 'exist') name = 'exists'
         if ((name == 'value' .or. name == 'exists') .and. kind == T_STRING) then
            call symbol_query(name)
            return
         elseif (name == 'value' .or. name == 'exists') then
            call syntax(name//' takes a quoted variable name', at)
            return
         endif
         if (name == 'index' .and. kind == T_NAME) then
            if (token == 'split') then
               block
                  type(value_list) :: list !< Its elements.

                  call split_call(list)
                  if (iostat /= 0_I4P) return
                  call array_find(list, at, named=.false.)
               endblock
               return
            endif
            if (present(symbols)) then
               if (symbols%array_index(token) > 0_I4P) then
                  call array_find(symbols%arrays(symbols%array_index(token))%list, at)
                  return
               endif
            endif
         endif
         if (name == 'join') then
            call join_call(at)
            return
         endif
         if (name == 'split') then
            call syntax('split() is an array: assign it (A = split(s)), print it, size it |split(s)|, or pass it to '// &
                        'index() or join()', at)
            return
         endif
         if (name == 'column' .and. kind == T_STRING) then
            if (present(variable)) then
               call syntax('columns are only valid in using, not in a function', at)
               return
            endif
            call push(self%names, name_object(token))
            call next
            call expect(')')
            call emit(OP_COLUMN_NAMED, arg=size(self%names, kind=I4P))
            return
         endif
         nargs = 0_I4P
         first = size(self%code, kind=I4P) + 1_I4P
         if (.not. (kind == T_OPERATOR .and. token == ')')) then
            do
               call parse_ternary
               nargs = nargs + 1_I4P
               if (.not. accept(',')) exit
            enddo
         endif
         call expect(')')
         if (iostat /= 0_I4P) return
         if (name(1:1) == '$') then
            call block_call(name, nargs, at)
            return
         endif
         if (name == 'rand') then
            ! gnuplot's pseudo-random numbers: run on each evaluation
            if (nargs /= 1_I4P) then
               call syntax('rand needs 1 argument', at)
            else
               call emit(OP_RAND)
            endif
            return
         endif
         if (any(MATH_FUNCTIONS == name)) then
            ! gnuplot's special functions (foresight_mathlib)
            f = findloc(MATH_FUNCTIONS, name, dim=1)
            if ((name == 'weekdate_iso' .or. name == 'weekdate_cdc') .and. nargs == 2_I4P) then
               ! the day omitted: the first of the week
               call emit(OP_CONSTANT, v=int_value(1_I8P))
               nargs = 3_I4P
            endif
            if (nargs /= MATH_ARGS(f)) then
               call syntax(name//' needs '//trim(adjustl(int_text(MATH_ARGS(f))))//' argument'// &
                           trim(merge('s', ' ', MATH_ARGS(f) /= 1_I4P)), at)
            else
               call emit(OP_SPECIAL, arg=f)
            endif
            return
         endif
         f = findloc(FUNCTIONS, name, dim=1)
         if (any(STRING_FUNCTIONS == name)) then
            f = findloc(STRING_FUNCTIONS, name, dim=1)
            if (nargs < LEAST_ARGS(f) .or. nargs > MOST_ARGS(f)) then
               if (LEAST_ARGS(f) == MOST_ARGS(f)) then
                  call syntax(name//' needs '//trim(adjustl(int_text(LEAST_ARGS(f))))//' argument'// &
                              trim(merge('s', ' ', LEAST_ARGS(f) /= 1_I4P)), at)
               else
                  call syntax(name//' needs a format', at)
               endif
               return
            endif
            call emit(OP_CALL, arg=f, v=int_value(int(nargs, I8P)))
         elseif (name == 'atan2') then
            if (nargs /= 2_I4P) call syntax('atan2 needs 2 arguments', at)
            call emit(OP_ATAN2)
         elseif (name == 'voxel') then
            ! gnuplot 6.0's voxel(x, y, z): the active voxel grid's value there
            if (nargs /= 3_I4P) call syntax('voxel needs 3 arguments', at)
            call emit(OP_VOXEL)
         elseif (name == 'timecolumn') then
            if (present(variable)) then
               call syntax(name//' is only valid in using, not in a function', at)
            elseif (nargs /= 1_I4P .and. nargs /= 2_I4P) then
               call syntax(name//' needs a column and an optional time format', at)
            else
               ! without a format, the timefmt now
               if (nargs == 1_I4P) then
                  if (present(symbols)) then
                     if (allocated(symbols%timefmt)) then
                        call emit(OP_CONSTANT, v=string_value(symbols%timefmt))
                     else
                        call emit(OP_CONSTANT, v=string_value(DEFAULT_TIMEFMT))
                     endif
                  else
                     call emit(OP_CONSTANT, v=string_value(DEFAULT_TIMEFMT))
                  endif
               endif
               call emit(OP_TIMECOLUMN)
            endif
         elseif (name == 'system') then
            if (nargs /= 1_I4P) then
               call syntax('system needs 1 argument, a shell command', at)
            else
               call run_system(first, at)
            endif
         elseif (name == 'time') then
            ! time(0) the integer seconds now, time(0.0) with their fraction, time("format") the time now as text: a
            ! constant of the compilation
            if (nargs /= 1_I4P) then
               call syntax('time needs 1 argument', at)
            else
               call time_now
            endif
         elseif (any(ROW_FUNCTIONS == name)) then
            if (present(variable)) then
               call syntax(name//' is only valid in using, not in a function', at)
            elseif (nargs /= 1_I4P) then
               call syntax(name//' needs 1 argument', at)
            elseif (name(1:3) == 'str') then
               call emit(OP_STRCOL)
            else
               call emit(OP_COLUMNHEAD)
            endif
         elseif (name == 'column' .and. present(variable)) then
            call syntax('columns are only valid in using, not in a function', at)
         elseif (name == 'column' .or. f > 0) then
            if (nargs /= 1_I4P) call syntax(name//' needs 1 argument', at)
            if (name == 'column') then
               call column_of
            else
               call emit(OP_FUNCTION, arg=f)
            endif
         else
            call user_call(name, nargs, at)
         endif
      case (T_STRING)
         call emit(OP_CONSTANT, v=string_value(token))
         call next
      case (T_OPERATOR)
         if (accept('(')) then
            call parse_ternary
            ! gnuplot's serial evaluation `(a, b)`: each evaluated, the last the value
            do while (accept(','))
               call parse_ternary
               call emit(OP_COLLAPSE, arg=1_I4P)
               depth = depth - 1_I4P
            enddo
            call expect(')')
         elseif (accept('|')) then
            call cardinality
         else
            call syntax('unexpected "'//token//'"')
         endif
      case default
         call syntax('unexpected end')
      endselect
      endsubroutine parse_primary

      subroutine cardinality
      !< `|A|`, the size of an array, or `|$D|`, the lines of a datablock: the current token the name.
      integer(I4P) :: n  !< Size.
      integer(I4P) :: at !< Name position.
      integer(I4P) :: j  !< Character counter.
      character(len=:), allocatable :: text  !< Datablock lines.
      logical                       :: found !< A datablock.
      character(len=:), allocatable :: name  !< Array name.
      integer(I4P)                  :: k     !< Array index.
      logical                       :: sliced !< A slice read.

      at = start
      name = token
      n = -1_I4P
      if (kind == T_NAME .and. token == 'split') then
         ! the size of gnuplot's split(), |split(s)|
         block
            type(value_list) :: list !< Its elements.

            call split_call(list)
            if (iostat /= 0_I4P) return
            call expect('|')
            if (iostat /= 0_I4P) return
            call emit(OP_CONSTANT, v=int_value(int(size(list%items), I8P)))
         endblock
         return
      endif
      if (kind == T_NAME .and. present(symbols)) then
         if (symbols%is_array(token)) then
            n = symbols%array_size(token)
         elseif (token(1:1) == '$') then
            call symbols%string_of(token, text, found)
            if (found) then
               n = 0_I4P
               do j = 1_I4P, len(text, kind=I4P)
                  if (text(j:j) == new_line('a')) n = n + 1_I4P
               enddo
            endif
         endif
      endif
      if (n < 0_I4P) then
         if (loose .and. kind == T_NAME) then
            n = 0_I4P
         else
            call syntax('|...| takes an array or a datablock', at)
            return
         endif
      endif
      call next
      if (present(symbols) .and. kind == T_OPERATOR .and. token == '[') then
         k = symbols%array_index(name)
         if (k > 0_I4P) then
            ! the size of a slice, |A[i:j]|
            call next
            call element(symbols%arrays(k)%list, name, at, sizing=.true., sliced=sliced)
            if (iostat == 0_I4P .and. .not. sliced) call syntax('|...| takes an array or a datablock', at)
            call expect('|')
            return
         endif
      endif
      call expect('|')
      if (iostat /= 0_I4P) return
      call emit(OP_CONSTANT, v=int_value(int(n, I8P)))
      endsubroutine cardinality

      recursive subroutine split_call(list)
      !< gnuplot 6.0 `split(string [, separator])`, its arguments known now: the current token is `split`, left after the
      !< closing parenthesis.
      type(value_list), intent(out) :: list  !< The pieces.
      type(value_object)            :: text  !< String.
      type(value_object)            :: sep   !< Separator.
      integer(I4P)                  :: first !< First instruction of an argument.
      integer(I4P)                  :: at    !< Call position.

      allocate(list%items(0), list%set(0))
      at = start
      call next
      call expect('(')
      first = size(self%code, kind=I4P) + 1_I4P
      call parse_ternary
      call fold(first, text)
      sep = string_value(' ')
      if (accept(',')) then
         first = size(self%code, kind=I4P) + 1_I4P
         call parse_ternary
         call fold(first, sep)
      endif
      call expect(')')
      if (iostat /= 0_I4P) return
      if (.not. (text%is_string .and. sep%is_string)) then
         call syntax('split takes strings: split("string" [, "separator"])', at)
         return
      endif
      list = split_list(text%s, sep%s)
      endsubroutine split_call

      recursive subroutine join_call(at)
      !< gnuplot 6.0 `join(A, separator)` (A an array or `split(...)`, the separator known now): the text of the string
      !< elements, the separator between every two elements (other elements add none), a constant; the current token
      !< follows the parenthesis.
      integer(I4P), intent(in)      :: at    !< Call position.
      type(value_list)              :: list  !< Elements.
      type(value_object)            :: sep   !< Separator.
      integer(I4P)                  :: first !< First instruction of the separator.
      integer(I4P)                  :: k     !< Element counter.
      integer(I4P)                  :: a     !< Array index.
      character(len=:), allocatable :: text  !< Joined text.

      if (kind == T_NAME .and. token == 'split') then
         call split_call(list)
      elseif (kind == T_NAME .and. present(symbols)) then
         a = symbols%array_index(token)
         if (a == 0_I4P) then
            call syntax('join: expecting join(array, "separator")', at)
            return
         endif
         ! through an index variable: nvfortran 26.9 stops ("bad dtype") on the array indexed by the function result
         list = symbols%arrays(a)%list
         call next
      else
         call syntax('join: expecting join(array, "separator")', at)
         return
      endif
      call expect(',')
      first = size(self%code, kind=I4P) + 1_I4P
      call parse_ternary
      call fold(first, sep)
      call expect(')')
      if (iostat /= 0_I4P) return
      if (.not. sep%is_string) then
         call syntax('join: expecting join(array, "separator")', at)
         return
      endif
      text = ''
      do k = 1_I4P, size(list%items, kind=I4P)
         if (list%set(k)) then
            if (list%items(k)%is_string) text = text//list%items(k)%s
         endif
         if (k < size(list%items, kind=I4P)) text = text//sep%s
      enddo
      call emit(OP_CONSTANT, v=string_value(text))
      endsubroutine join_call

      recursive subroutine array_find(list, at, named)
      !< `index(A, value)`: the first element of `list` equal to the value (numbers by value, strings by text), 0 if
      !< none; the current token is the array name (after it with `named` false: `split(...)` read), the value a constant.
      type(value_list), intent(in)           :: list  !< Array elements.
      integer(I4P),     intent(in)           :: at    !< Call position.
      logical,          intent(in), optional :: named !< The current token is the array name.
      integer(I4P)                           :: last  !< Last instruction.
      integer(I4P)                           :: k     !< Element counter.
      integer(I8P)                           :: found !< Index found.

      if (.not. present(named)) then
         call next
      elseif (named) then
         call next
      endif
      call expect(',')
      call parse_ternary
      call expect(')')
      if (iostat /= 0_I4P) return
      last = size(self%code, kind=I4P)
      if (self%code(last)%op /= OP_CONSTANT) then
         call syntax('index(A, value) takes a constant value', at)
         return
      endif
      found = 0_I8P
      associate(v => self%code(last)%v)
         do k = 1_I4P, size(list%items, kind=I4P)
            if (.not. list%set(k)) cycle
            if (v%is_string .neqv. list%items(k)%is_string) cycle
            if (v%is_string) then
               if (v%s /= list%items(k)%s) cycle
            elseif (real_of(v) /= real_of(list%items(k)) .or. v%im /= list%items(k)%im) then
               cycle
            endif
            found = int(k, I8P)
            exit
         enddo
      endassociate
      self%code(last)%v = int_value(found)
      endsubroutine array_find

      recursive subroutine element(list, name, at, sizing, sliced)
      !< `name[i]`, an element of `list` (an array, or the lines of a datablock): the current token follows `[`. A
      !< constant index is resolved now, another at run time. `name[i:j][k]` is an element of a slice; with `sizing`
      !< (inside `|...|`) a slice `name[i:j]` alone leaves its size as a constant.
      type(value_list), intent(in)           :: list   !< Elements.
      character(len=*), intent(in)           :: name   !< Array or datablock name.
      integer(I4P),     intent(in)           :: at     !< Name position.
      logical,          intent(in), optional :: sizing !< Inside `|...|`.
      logical,          intent(out), optional :: sliced !< A slice was read.
      integer(I4P)                 :: last  !< Last instruction.
      integer(I8P)                 :: i     !< Index.
      logical                      :: found !< A numeric index.
      integer(I4P)                 :: first !< First instruction of the index.
      type(value_list)             :: piece !< A slice.
      logical                      :: size_only !< Inside `|...|`.

      size_only = .false.
      if (present(sizing)) size_only = sizing
      if (present(sliced)) sliced = .false.

      first = size(self%code, kind=I4P) + 1_I4P
      if (kind == T_OPERATOR .and. (token == ':' .or. token == '*')) then
         ! a slice from the first element, A[:j] or A[*:j]
         if (token == '*') call next
         call emit(OP_CONSTANT, v=int_value(1_I8P))
      else
         call parse_ternary
      endif
      if (iostat /= 0_I4P) return
      if (kind == T_OPERATOR) then
         if (token == ':') then
            call slice(list, first, piece)
            if (iostat /= 0_I4P) return
            if (present(sliced)) sliced = .true.
            if (accept('[')) then
               ! an element of the slice, A[i:j][k]
               call element(piece, name//'[i:j]', at)
            elseif (size_only) then
               call emit(OP_CONSTANT, v=int_value(int(size(piece%items), I8P)))
            elseif (.not. size_only) then
               call syntax('the slice '//name//'[i:j] is an array: print it, size it |'//name//'[i:j]| or assign it', &
                           at)
            endif
            return
         endif
      endif
      call expect(']')
      if (iostat /= 0_I4P) return
      if (element_assigned(name)) then
         ! an array this expression assigns elements of: read when run
         call emit(OP_FETCH_ELEMENT, arg=store_slot(name))
         return
      endif
      last = size(self%code, kind=I4P)
      if (self%code(last)%op == OP_CONSTANT) then
         call index_of(self%code(last)%v, i, found)
         if (.not. found) then
            call syntax('array index of '//name//' is not a number', at)
            return
         elseif (i >= 1_I8P .and. i <= size(list%items, kind=I8P)) then
            if (list%set(i)) then
               self%code(last)%v = list%items(i)
               return
            endif
         endif
         ! out of range or without a value: known when (if) it is evaluated, as gnuplot (1 ? 5 : A[9] is 5)
      endif
      call push(self%lists, list)
      call emit(OP_ELEMENT, arg=size(self%lists, kind=I4P))
      endsubroutine element

      recursive subroutine slice(list, first, piece)
      !< `[i:j]` of `list`: the instructions from `first` its first end, the current token `:`; both ends known now
      !< (an empty or `*` end is the first or the last element), clamped to the list, as gnuplot.
      type(value_list), intent(in)  :: list  !< Elements.
      integer(I4P),     intent(in)  :: first !< First instruction of the first end.
      type(value_list), intent(out) :: piece !< The slice.
      type(value_object)            :: v     !< An end.
      integer(I8P)                  :: ends(2) !< First and last index.
      logical                       :: found !< A numeric end.
      integer(I4P)                  :: second !< First instruction of the second end.

      call fold(first, v)
      if (iostat /= 0_I4P) return
      call index_of(v, ends(1), found)
      if (.not. found) call syntax('a slice needs numeric ends')
      call next
      if (kind == T_OPERATOR .and. (token == ']' .or. token == '*')) then
         if (token == '*') call next
         ends(2) = size(list%items, kind=I8P)
      else
         second = size(self%code, kind=I4P) + 1_I4P
         call parse_ternary
         call fold(second, v)
         if (iostat /= 0_I4P) return
         call index_of(v, ends(2), found)
         if (.not. found) call syntax('a slice needs numeric ends')
      endif
      call expect(']')
      if (iostat /= 0_I4P) return
      piece = slice_list(list, ends(1), ends(2))
      endsubroutine slice

      subroutine fold(first, v)
      !< The value of the instructions from `first` on, known now (no column, no function argument), then dropped.
      integer(I4P),       intent(in)  :: first   !< First instruction.
      type(value_object), intent(out) :: v       !< Value.
      type(expression_object)         :: part    !< The instructions alone.
      logical                         :: defined !< Defined.
      integer(I4P)                    :: error   !< Type error.
      integer(I4P)                    :: k       !< Instruction counter.

      v = int_value(1_I8P)
      if (iostat /= 0_I4P) return
      if (loose) then
         call truncate_to(first)
         depth = depth - 1_I4P
         return
      endif
      do k = first, size(self%code, kind=I4P)
         select case (self%code(k)%op)
         case (OP_COLUMN, OP_COLUMN_NAMED, OP_COLUMN_OF, OP_LOAD, OP_STRCOL, OP_COLUMNHEAD, OP_TIMECOLUMN, OP_RECURSE, &
               OP_BLOCK)
            call syntax('the ends of a slice are known now: no column, no function argument, no function block')
            return
         endselect
      enddo
      part%code = self%code(first:)
      do k = 1_I4P, size(part%code, kind=I4P)
         select case (part%code(k)%op)
         case (OP_JUMP, OP_JUMP_UNLESS, OP_AND_JUMP, OP_OR_JUMP)
            part%code(k)%arg = part%code(k)%arg - first + 1_I4P
         endselect
      enddo
      part%depth = self%depth
      part%degrees = self%degrees
      if (allocated(self%lists)) part%lists = self%lists
      allocate(part%names(0))
      part%stores = self%stores
      call run(part, [real(R8P) ::], 0_I4P, v, defined, error)
      if (.not. defined) call syntax(error_text(error))
      depth = depth - 1_I4P
      call truncate_to(first)
      endsubroutine fold

      subroutine run_system(first, at)
      !< `system(command)`, the instructions from `first` its argument: the command, known now (no column, no argument
      !< of a user function), runs now and its standard output (one trailing newline dropped) replaces it, as gnuplot.
      !< A function body checked alone does not run it.
      integer(I4P), intent(in)      :: first   !< First instruction of the argument.
      integer(I4P), intent(in)      :: at      !< Call position.
      type(expression_object)       :: command !< The argument alone.
      type(value_object)            :: v       !< Its value.
      character(len=:), allocatable :: output  !< Command output.
      logical                       :: defined !< Defined.
      integer(I4P)                  :: error   !< Type error.
      integer(I4P)                  :: status  !< Exit status.
      integer(I4P)                  :: k       !< Instruction counter.

      if (iostat /= 0_I4P) return
      if (loose) then
         call truncate_to(first)
         call emit(OP_CONSTANT, v=string_value(''))
         depth = depth - 1_I4P
         return
      endif
      do k = first, size(self%code, kind=I4P)
         select case (self%code(k)%op)
         case (OP_COLUMN, OP_COLUMN_NAMED, OP_COLUMN_OF, OP_LOAD, OP_STRCOL, OP_COLUMNHEAD, OP_TIMECOLUMN, OP_RECURSE, &
               OP_BLOCK)
            call syntax('system takes a command known now: no column, no function argument, no recursion, no '// &
                        'function block', at)
            return
         endselect
      enddo
      ! the argument's instructions alone, their jump targets moved with them
      command%code = self%code(first:)
      do k = 1_I4P, size(command%code, kind=I4P)
         select case (command%code(k)%op)
         case (OP_JUMP, OP_JUMP_UNLESS, OP_AND_JUMP, OP_OR_JUMP)
            command%code(k)%arg = command%code(k)%arg - first + 1_I4P
         endselect
      enddo
      command%depth = self%depth
      command%degrees = self%degrees
      if (allocated(self%lists)) command%lists = self%lists
      allocate(command%names(0))
      call run(command, [real(R8P) ::], 0_I4P, v, defined, error)
      if (.not. defined) then
         call syntax('system: '//error_text(error), at)
         return
      elseif (.not. v%is_string) then
         call syntax('system takes a string, the shell command', at)
         return
      endif
      flush(output_unit)
      call command_output(v%s, output, status)
      if (len(output) > 0) then
         if (output(len(output):len(output)) == new_line('a')) output = output(1:len(output) - 1)
      endif
      call truncate_to(first)
      call emit(OP_CONSTANT, v=string_value(output))
      depth = depth - 1_I4P
      endsubroutine run_system

      subroutine truncate_to(first)
      !< Drop the instructions from `first` on.
      integer(I4P), intent(in)              :: first !< First instruction dropped.
      type(instruction_object), allocatable :: kept(:) !< Instructions kept.

      kept = self%code(1:first - 1_I4P)
      call move_alloc(kept, self%code)
      endsubroutine truncate_to

      subroutine time_now
      !< `time(x)`, the last instruction its argument: the time now (UTC) replaces it, as an integer (`x` an integer), a
      !< real (`x` a real) or, `x` a format, as the text `strftime(x, now)`.
      integer(I4P) :: last     !< Last instruction.
      integer(I4P) :: dt(8)    !< date_and_time values.
      real(R8P)    :: now      !< Seconds since 1970 UTC.
      type(value_object) :: v  !< Result.

      last = size(self%code, kind=I4P)
      if (self%code(last)%op /= OP_CONSTANT) then
         call syntax('time takes a constant: time(0), time(0.0) or time("format")')
         return
      endif
      call date_and_time(values=dt)
      now = civil_time(int(dt(1), I8P), int(dt(2), I8P), int(dt(3), I8P), int(dt(5), I8P), int(dt(6), I8P), &
                       real(dt(7), R8P) + 0.001_R8P * real(dt(8), R8P)) - 60.0_R8P * real(dt(4), R8P)
      if (self%code(last)%v%is_string) then
         v = string_value(strftime(self%code(last)%v%s, now))
      elseif (self%code(last)%v%is_int) then
         v = int_value(floor(now, I8P))
      else
         v = value_object(r=now)
      endif
      self%code(last)%v = v
      endsubroutine time_now

      subroutine column_of
      !< `column(...)`: of a string constant (a user variable), the column of that header, as `column("name")`.
      integer(I4P) :: last !< Last instruction.

      last = size(self%code, kind=I4P)
      if (last > 0_I4P) then
         if (self%code(last)%op == OP_CONSTANT .and. self%code(last)%v%is_string) then
            call push(self%names, name_object(self%code(last)%v%s))
            self%code(last)%op = OP_COLUMN_NAMED
            self%code(last)%arg = size(self%names, kind=I4P)
            self%code(last)%v = value_object()
            return
         endif
      endif
      call emit(OP_COLUMN_OF)
      endsubroutine column_of

      subroutine symbol_query(name)
      !< `value("name")` (the variable's value, NaN if none) or `exists("name")` (1 or 0), resolved now: the current
      !< token is the quoted name.
      character(len=*), intent(in) :: name !< `value` or `exists`.
      integer(I4P)                 :: k    !< Variable index.

      logical                      :: is_array !< An array.

      k = 0_I4P
      is_array = .false.
      if (present(symbols)) then
         k = symbols%variable_index(token)
         is_array = symbols%array_index(token) > 0_I4P
      endif
      call next
      call expect(')')
      if (iostat /= 0_I4P) return
      if (name == 'exists') then
         call emit(OP_CONSTANT, v=logical_value(k > 0_I4P .or. is_array))
      elseif (k > 0_I4P) then
         call emit(OP_CONSTANT, v=symbols%variables(k)%v)
      else
         call emit(OP_CONSTANT, v=value_object(r=ieee_value(1.0_R8P, ieee_quiet_nan)))
      endif
      endsubroutine symbol_query

      function is_variable(name) result(yes)
      !< Whether `name` is the dummy variable (not seen inside a user function body).
      character(len=*), intent(in) :: name !< Name.
      logical                      :: yes  !< The variable.

      integer(I4P)                 :: f    !< Frame.

      yes = .false.
      if (.not. present(variable)) return
      ! inside `sum` frames only, the dummy variable is still seen
      do f = 1_I4P, size(frames, kind=I4P)
         if (frames(f)%name /= SUM_FRAME) return
      enddo
      yes = name == variable
      endfunction is_variable

      function sampled_column(name) result(k)
      !< Position of `name` among the sample variables (`sampled`), 0 if none.
      character(len=*), intent(in)  :: name !< Name.
      integer(I4P)                  :: k    !< Position.
      character(len=:), allocatable :: rest !< Names not yet compared.
      integer(I4P)                  :: w    !< Word counter.
      integer(I4P)                  :: b    !< Blank after the word.

      k = 0_I4P
      if (.not. present(sampled)) return
      rest = trim(adjustl(sampled))
      w = 0_I4P
      do while (len(rest) > 0)
         w = w + 1_I4P
         b = index(rest, ' ', kind=I4P)
         if (b == 0_I4P) b = len(rest, kind=I4P) + 1_I4P
         if (rest(1:b - 1_I4P) == name) then
            k = w
            return
         endif
         if (b > len(rest, kind=I4P)) exit
         rest = trim(adjustl(rest(b:)))
      enddo
      endfunction sampled_column

      recursive subroutine name_value(name, at)
      !< A name alone: a parameter of the function being compiled inline, the dummy variable, a user variable, `pi`.
      character(len=*), intent(in) :: name !< Name.
      integer(I4P),     intent(in) :: at   !< Position.
      integer(I4P)                 :: k    !< Parameter or variable index.

      ! the innermost frame, and those around a `sum` (whose variable alone it binds)
      block
         integer(I4P) :: f !< Frame.

         do f = size(frames, kind=I4P), 1_I4P, -1_I4P
            do k = 1_I4P, size(frames(f)%params, kind=I4P)
               if (frames(f)%params(k)%text == name) then
                  call emit(OP_LOAD, arg=frames(f)%base + k - 1_I4P)
                  return
               endif
            enddo
            if (frames(f)%name /= SUM_FRAME) exit
         enddo
      endblock
      ! a sample variable of a pseudo-file, its column (gnuplot sets a user variable: seen in function bodies too)
      k = sampled_column(name)
      if (k > 0_I4P) then
         call emit(OP_COLUMN, arg=k)
         return
      endif
      if (is_variable(name)) then
         call emit(OP_COLUMN, arg=1_I4P)
         return
      endif
      k = 0_I4P
      if (present(symbols)) k = symbols%array_index(name)
      if (k > 0_I4P) then
         if (.not. (kind == T_OPERATOR .and. token == '[')) then
            call syntax('array '//name//' needs an index, '//name//'[i], or |'//name//'|', at)
            return
         endif
         call next
         call element(symbols%arrays(k)%list, name, at)
         return
      endif
      if (present(symbols)) k = symbols%variable_index(name)
      if (run_time_name(name)) then
         ! a variable an expression assigns: its value when run (its value now if the store has none)
         block
            type(value_object) :: now   !< Value now.
            integer(I4P)       :: index !< Instruction index.

            now = value_object()
            if (k > 0_I4P) now = symbols%variables(k)%v
            call emit(OP_FETCH, arg=store_slot(name), v=now, k=index)
            self%code(index)%calls = merge(1_I4P, 0_I4P, k > 0_I4P)
         endblock
         return
      endif
      if (k > 0_I4P .and. name(1:1) == '$' .and. kind == T_OPERATOR .and. token == '[') then
         ! a datablock line, `$D[i]`
         if (symbols%variables(k)%v%is_string) then
            call next
            block
               type(value_list) :: lines !< Datablock lines.

               lines = lines_list(symbols%variables(k)%v%s)
               call element(lines, name, at)
            endblock
            return
         endif
      endif
      if (k == 0_I4P .and. loose .and. kind == T_OPERATOR .and. token == '[') then
         ! an array not yet declared, in a function body checked alone: its element stands for it
         call next
         call parse_ternary
         call expect(']')
         return
      endif
      if (k > 0_I4P) then
         call emit(OP_CONSTANT, v=symbols%variables(k)%v)
      elseif (name == 'pi') then
         call emit(OP_CONSTANT, v=value_object(r=PI))
      elseif (name == 'I') then
         ! gnuplot 6.0's imaginary unit, {0,1} (a variable a script may redefine, as pi)
         block
            type(value_object) :: unit !< {0,1}.

            unit%im = 1.0_R8P
            call emit(OP_CONSTANT, v=unit)
         endblock
      elseif (name == 'NaN') then
         ! gnuplot's predefined NaN (a variable a script may redefine, as pi)
         call emit(OP_CONSTANT, v=value_object(r=ieee_value(1.0_R8P, ieee_quiet_nan)))
      elseif (loose) then
         call emit(OP_CONSTANT, v=value_object())
      elseif (guarded > 0_I4P) then
         ! in an operand run only if a condition holds (`exists("Q") && Q == 1`, gnuplot's idiom): read when run, an
         ! undefined variable error then if it still has no value
         block
            integer(I4P) :: index !< Instruction index.

            call emit(OP_FETCH, arg=store_slot(name), v=value_object(), k=index)
            self%code(index)%calls = 0_I4P
         endblock
      else
         call syntax('undefined variable: '//name, at)
      endif
      endsubroutine name_value

      recursive subroutine user_call(name, nargs, at)
      !< A call of the user function `name` whose `nargs` arguments are on the stack: its body compiled inline, the
      !< arguments then dropped under its value.
      character(len=*), intent(in) :: name  !< Function name.
      integer(I4P),     intent(in) :: nargs !< Arguments given.
      integer(I4P),     intent(in) :: at    !< Position.
      character(len=:), allocatable :: saved_src   !< Reader state of the caller.
      character(len=:), allocatable :: saved_token !< Current token of the caller.
      type(value_object)            :: saved_number !< Current number of the caller.
      integer(I4P)                  :: saved(3)    !< Position, kind and start of the caller's token.
      integer(I4P)                  :: k           !< Function index.
      integer(I4P)                  :: n           !< Parameters.

      k = 0_I4P
      if (present(symbols)) k = symbols%function_index(name)
      if (size(frames) > 0 .and. k > 0_I4P) then
         do n = 1_I4P, size(frames, kind=I4P)
            if (frames(n)%name /= name) cycle
            if (loose) then
               ! a body checked alone calling itself (or an older definition): as an unknown function
               k = 0_I4P
            else
               call recurse_call(name, nargs, at)
               return
            endif
            exit
         enddo
      endif
      if (k == 0_I4P) then
         if (loose) then
            ! unknown here, resolved where the body is used: its value stands for the call
            if (nargs == 0_I4P) then
               call emit(OP_CONSTANT, v=value_object())
            elseif (nargs > 1_I4P) then
               call emit(OP_COLLAPSE, arg=nargs - 1_I4P)
               depth = depth - (nargs - 1_I4P)
            endif
         else
            call syntax('unknown function "'//name//'"', at)
         endif
         return
      endif
      associate(f => symbols%functions(k))
         n = size(f%params, kind=I4P)
         if (nargs /= n) then
            call syntax('function '//name//' requires '//trim(adjustl(int_text(n)))//' variable'// &
                        trim(merge('s', ' ', n /= 1_I4P)), at)
            return
         endif
         call push_frame(name=name, params=f%params, base=depth - nargs + 1_I4P)
         if (in_procedure) then
            ! inside a called body the nesting is known at run time: its frame is the first, this call the last
            call emit(OP_DEPTH, k=n)
            self%code(n)%calls = size(frames, kind=I4P) - 1_I4P
            n = size(f%params, kind=I4P)
         endif
         saved_src = src
         saved_token = token
         saved_number = number
         saved = [pos, kind, start]
         src = f%body
         pos = 1_I4P
         call next
         call parse_ternary
         if (iostat == 0_I4P .and. kind /= T_END) call syntax('unexpected "'//token//'"')
         if (iostat /= 0_I4P) iomsg = 'in function '//name//': '//iomsg
         src = saved_src
         token = saved_token
         number = saved_number
         pos = saved(1)
         kind = saved(2)
         start = saved(3)
         call pop_frame
      endassociate
      if (iostat /= 0_I4P) return
      if (nargs > 0_I4P) then
         call emit(OP_COLLAPSE, arg=nargs)
         depth = depth - nargs
      endif
      endsubroutine user_call

      recursive subroutine sum_expression
      !< gnuplot `sum [VAR = START:END] EXPRESSION`, the current token `[`: the ends known now (integers), the expression
      !< compiled once per value of VAR (a stack slot read as a function argument, the names around still seen) and the
      !< terms added; an empty range is the integer 0, as gnuplot. EXPRESSION extends as far as an expression goes.
      character(len=:), allocatable :: var      !< Summation variable.
      character(len=:), allocatable :: body_token !< First token of the expression.
      type(value_object)            :: v        !< An end.
      type(value_object)            :: body_number !< Its number.
      integer(I8P)                  :: ends(2)  !< First and last values.
      integer(I8P)                  :: i        !< Value.
      integer(I4P)                  :: body(3)  !< Reader state at the expression: position, kind, start.
      integer(I4P)                  :: first    !< First instruction of an end.
      integer(I4P)                  :: j        !< Character counter.
      logical                       :: found    !< A numeric end.
      type(name_object)             :: param(1) !< VAR, as a parameter (components, not a constructor: nvfortran).
      character(len=*), parameter   :: NAME_CHARS = UNAME_CHARS

      if (in_procedure) then
         call syntax('sum is not supported inside a function block')
         return
      endif
      ! `VAR =`, read from the text (a lone = is no operator)
      j = pos
      do while (j <= len(src, kind=I4P))
         if (src(j:j) /= ' ') exit
         j = j + 1_I4P
      enddo
      start = j
      do while (j <= len(src, kind=I4P))
         if (scan(src(j:j), NAME_CHARS) == 0) exit
         j = j + 1_I4P
      enddo
      var = src(start:j - 1_I4P)
      param(1)%text = var
      do while (j <= len(src, kind=I4P))
         if (src(j:j) /= ' ') exit
         j = j + 1_I4P
      enddo
      if (len(var) == 0 .or. j > len(src, kind=I4P)) then
         call syntax('expecting sum [<var> = <start>:<end>] <expression>')
         return
      endif
      if (src(j:j) /= '=' .or. scan(var(1:1), UNAME_START) == 0) then
         call syntax('expecting sum [<var> = <start>:<end>] <expression>')
         return
      endif
      pos = j + 1_I4P
      call next
      if (iostat /= 0_I4P) return
      do j = 1_I4P, 2_I4P
         first = size(self%code, kind=I4P) + 1_I4P
         call parse_ternary
         if (iostat /= 0_I4P) return
         call fold(first, v)
         if (iostat /= 0_I4P) return
         call index_of(v, ends(j), found)
         if (.not. found) then
            call syntax('the ends of a sum are integers')
            return
         endif
         call expect(trim(merge(':', ']', j == 1_I4P)))
         if (iostat /= 0_I4P) return
      enddo
      if (loose) ends(2) = ends(1)
      if (ends(2) - ends(1) >= 10000_I8P) then
         call syntax('a sum of more than 10000 terms is not supported')
         return
      endif
      body = [pos, kind, start]
      body_token = token
      body_number = number
      i = ends(1)
      do
         ! one term: VAR's value pushed, the expression compiled reading it, then VAR dropped under the term
         pos = body(1)
         kind = body(2)
         start = body(3)
         token = body_token
         number = body_number
         call emit(OP_CONSTANT, v=int_value(i))
         call push_frame(name=SUM_FRAME, params=param, base=depth)
         call parse_ternary
         call pop_frame
         if (iostat /= 0_I4P) return
         call emit(OP_COLLAPSE, arg=1_I4P)
         depth = depth - 1_I4P
         if (ends(2) < ends(1)) then
            ! an empty sum: 0, the expression read once to pass it
            call emit(OP_CONSTANT, v=int_value(0_I8P))
            call emit(OP_COLLAPSE, arg=1_I4P)
            depth = depth - 1_I4P
            exit
         endif
         if (i > ends(1)) call emit(OP_ADD)
         if (i >= ends(2)) exit
         i = i + 1_I8P
      enddo
      endsubroutine sum_expression

      subroutine push_frame(name, params, base)
      !< Push the frame of a user function compiled inline (by a temporary: see `push`).
      character(len=*),  intent(in)   :: name      !< Function name.
      type(name_object), intent(in)   :: params(:) !< Parameter names.
      integer(I4P),      intent(in)   :: base      !< Stack slot of the first argument.
      type(frame_object), allocatable :: grown(:)  !< Frames, one more.
      integer(I4P)                    :: n         !< Frames before the push.

      n = size(frames, kind=I4P)
      allocate(grown(n + 1_I4P))
      grown(1:n) = frames
      grown(n + 1_I4P)%name = name
      grown(n + 1_I4P)%params = params
      grown(n + 1_I4P)%base = base
      call move_alloc(grown, frames)
      endsubroutine push_frame

      subroutine pop_frame
      !< Pop the innermost frame (by a temporary: see `push`).
      type(frame_object), allocatable :: shrunk(:) !< Frames, one less.

      shrunk = frames(1:size(frames) - 1)
      call move_alloc(shrunk, frames)
      endsubroutine pop_frame

      pure function int_text(n) result(s)
      !< Decimal text of `n`.
      integer(I4P), intent(in) :: n !< Number.
      character(len=12)        :: s !< Text.

      write(s, '(I0)') n
      endfunction int_text
   endsubroutine compile_expression

   recursive subroutine assign(self, name, text, iostat, iomsg, degrees, host)
   !< gnuplot `name = text`: the value of the expression now, integer, real or string, kept as a constant (a
   !< redefinition replaces it). Columns, undefined values (`1/0`), type errors and bad names are errors.
   class(symbols_object),         intent(inout), target :: self    !< Symbols.
   character(len=*),              intent(in)           :: name    !< Variable name.
   character(len=*),              intent(in)           :: text    !< Expression.
   integer(I4P),                  intent(out)          :: iostat  !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg   !< Error message.
   logical,                       intent(in), optional :: degrees !< Angles in degrees.
   class(expression_host),        intent(inout), optional :: host    !< Interpreter (see `expression_host`).
   type(expression_object)                             :: e       !< Compiled expression.
   type(value_object)                                  :: v       !< Value.
   logical                                             :: defined !< Defined.
   integer(I4P)                                        :: error   !< Type error.

   call check_name(name, iostat, iomsg)
   if (iostat /= 0_I4P) return
   call e%compile(text, iostat, iomsg, degrees=degrees, symbols=self)
   if (iostat /= 0_I4P) return
   if (e%first_column() > 0_I4P .or. any(e%code%op == OP_COLUMN) .or. any(e%code%op == OP_COLUMN_OF) .or. &
       size(e%names) > 0) then
      iostat = 1_I4P
      iomsg = 'columns are only valid in using, not in "'//name//' = '//text//'"'
      return
   endif
   call run(e, [real(R8P) ::], 0_I4P, v, defined, error, host=host)
   ! gnuplot's undefined value assigns nothing
   if (.not. defined .and. error == E_UNDEF) return
   if (.not. defined) then
      iostat = 1_I4P
      if (error /= E_NONE) then
         iomsg = error_text(error, host)//': '//name//' = '//text
      else
         iomsg = 'undefined value: '//name//' = '//text
      endif
      return
   endif
   call self%store(name, v)
   endsubroutine assign

   subroutine define(self, name, params, body, iostat, iomsg)
   !< gnuplot `name(params) = body`: the body is checked now, its names resolved when the function is called (a
   !< redefinition replaces it). Builtin function names, repeated or bad parameter names and recursion are errors.
   class(symbols_object),         intent(inout) :: self      !< Symbols.
   character(len=*),              intent(in)    :: name      !< Function name.
   character(len=*),              intent(in)    :: params(:) !< Parameter names.
   character(len=*),              intent(in)    :: body      !< Body.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   type(expression_object)                      :: e         !< Body check.
   type(name_object), allocatable               :: names(:)  !< Parameters.
   type(user_function)                          :: fn        !< New function.
   integer(I4P)                                 :: k         !< Counter.
   integer(I4P)                                 :: j         !< Earlier parameter counter.

   call check_name(name, iostat, iomsg)
   if (iostat /= 0_I4P) return
   if (any(FUNCTIONS == name) .or. any(STRING_FUNCTIONS == name) .or. any(ROW_FUNCTIONS == name) .or. &
       any(MATH_FUNCTIONS == name) .or. &
       name == 'atan2' .or. name == 'column' .or. name == 'value' .or. name == 'exists' .or. name == 'time' .or. &
       name == 'voxel') then
      iostat = 1_I4P
      iomsg = '"'//name//'" is a builtin function'
      return
   endif
   allocate(names(0))
   do k = 1_I4P, size(params, kind=I4P)
      call check_name(trim(params(k)), iostat, iomsg)
      if (iostat /= 0_I4P) return
      do j = 1_I4P, size(names, kind=I4P)
         if (names(j)%text == trim(params(k))) then
            iostat = 1_I4P
            iomsg = 'repeated parameter "'//trim(params(k))//'" of '//name
            return
         endif
      enddo
      call push(names, name_object(trim(params(k))))
   enddo
   call compile_expression(e, body, iostat, iomsg, symbols=self, frame_name=name, parameters=names, lenient=.true.)
   if (iostat /= 0_I4P) then
      iomsg = 'in function '//name//': '//iomsg
      return
   endif
   ! the variables the body assigns are read at run time wherever compiled from now on
   if (.not. allocated(self%assigned)) allocate(self%assigned(0))
   if (allocated(e%stores)) then
      do k = 1_I4P, size(e%stores, kind=I4P)
         if (.not. any_name(self%assigned, e%stores(k)%text)) call push_name(self%assigned, e%stores(k))
      enddo
   endif
   ! by components: nvfortran 26.9 blanks `body` in user_function(name=name, params=names, body=body)
   fn%name = name
   fn%params = names
   fn%body = body
   if (.not. allocated(self%functions)) allocate(self%functions(0))
   k = self%function_index(name)
   if (k > 0_I4P) then
      self%functions(k) = fn
   else
      call push(self%functions, fn)
   endif
   endsubroutine define

   recursive subroutine constant(self, text, v, iostat, iomsg, degrees, host)
   !< Value of the constant expression `text` (numbers, user variables and functions, `pi`), as a range end
   !< `[0:2*pi]`; columns and undefined values are errors.
   class(symbols_object),         intent(in), target   :: self    !< Symbols.
   character(len=*),              intent(in)           :: text    !< Expression.
   real(R8P),                     intent(out)          :: v       !< Value.
   integer(I4P),                  intent(out)          :: iostat  !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg   !< Error message.
   logical,                       intent(in), optional :: degrees !< Angles in degrees.
   class(expression_host),        intent(inout), optional :: host    !< Interpreter (see `expression_host`).
   type(expression_object)                             :: e       !< Compiled expression.
   type(value_object)                                  :: value   !< Typed value.
   logical                                             :: defined !< Defined.
   integer(I4P)                                        :: error   !< Type error.

   v = 0.0_R8P
   call e%compile(text, iostat, iomsg, degrees=degrees, symbols=self)
   if (iostat /= 0_I4P) return
   if (any(e%code%op == OP_COLUMN) .or. any(e%code%op == OP_COLUMN_OF) .or. size(e%names) > 0) then
      iostat = 1_I4P
      iomsg = 'columns are only valid in using, not in "'//text//'"'
      return
   endif
   call run(e, [real(R8P) ::], 0_I4P, value, defined, error, host=host)
   if (defined .and. value%is_string) call numeric(value, defined, error)
   if (.not. defined) then
      iostat = 1_I4P
      if (error /= E_NONE) then
         iomsg = error_text(error, host)//': '//text
      else
         iomsg = 'undefined value: '//text
      endif
      return
   endif
   v = real_of(value)
   endsubroutine constant

   recursive subroutine text_of(self, text, value, is_string, iostat, iomsg, degrees, host)
   !< Value of the constant expression `text` as text: a string as it is (`is_string`), a number as gnuplot's `print`
   !< shows it (`3`, `2.5`, `100.0`, `1e+20`). Columns, undefined values and type errors are errors.
   class(symbols_object),         intent(in), target   :: self      !< Symbols.
   character(len=*),              intent(in)           :: text      !< Expression.
   character(len=:), allocatable, intent(out)          :: value     !< Value as text.
   logical,                       intent(out)          :: is_string !< A string.
   integer(I4P),                  intent(out)          :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg     !< Error message.
   logical,                       intent(in), optional :: degrees   !< Angles in degrees.
   class(expression_host),        intent(inout), optional :: host    !< Interpreter (see `expression_host`).
   type(expression_object)                             :: e         !< Compiled expression.
   type(value_object)                                  :: v         !< Typed value.
   logical                                             :: defined   !< Defined.
   integer(I4P)                                        :: error     !< Type error.

   value = ''
   is_string = .false.
   call e%compile(text, iostat, iomsg, degrees=degrees, symbols=self)
   if (iostat /= 0_I4P) return
   if (any(e%code%op == OP_COLUMN) .or. any(e%code%op == OP_COLUMN_OF) .or. size(e%names) > 0) then
      iostat = 1_I4P
      iomsg = 'columns are only valid in using, not in "'//text//'"'
      return
   endif
   call run(e, [real(R8P) ::], 0_I4P, v, defined, error, host=host)
   if (.not. defined .and. error == E_UNDEF) then
      ! gnuplot's print of the undefined value
      value = '<undefined>'
      return
   endif
   if (.not. defined) then
      iostat = 1_I4P
      if (error /= E_NONE) then
         iomsg = error_text(error, host)//': '//text
      else
         iomsg = 'undefined value: '//text
      endif
      return
   endif
   is_string = v%is_string
   value = number_text(v)
   endsubroutine text_of

   pure subroutine clear(self)
   !< Forget every variable and function.
   class(symbols_object), intent(inout) :: self !< Symbols.

   if (allocated(self%variables)) deallocate(self%variables)
   if (allocated(self%functions)) deallocate(self%functions)
   if (allocated(self%arrays)) deallocate(self%arrays)
   if (allocated(self%assigned)) deallocate(self%assigned)
   endsubroutine clear

   pure subroutine set_value(self, name, v, is_int)
   !< Set the variable `name` to the real `v` (an integer with `is_int`), creating it: `fit` sets its parameters and
   !< results so. The name is not checked.
   class(symbols_object), intent(inout) :: self   !< Symbols.
   character(len=*),      intent(in)    :: name   !< Variable name.
   real(R8P),             intent(in)    :: v      !< Value.
   logical,               intent(in)    :: is_int !< Integer value.
   type(value_object)                   :: value  !< Value.
   value%is_int = is_int
   if (is_int) then
      value%i = nint(v, I8P)
      value%r = real(value%i, R8P)
   else
      value%r = v
   endif
   call self%store(name, value)
   endsubroutine set_value

   pure subroutine set_string(self, name, text)
   !< Set the variable `name` to the string `text`, creating it. The name is not checked.
   class(symbols_object), intent(inout) :: self !< Symbols.
   character(len=*),      intent(in)    :: name !< Variable name.
   character(len=*),      intent(in)    :: text !< Value.

   call self%store(name, string_value(text))
   endsubroutine set_string

   pure subroutine save_variable(self, name, saved)
   !< The state of the variable `name` (its value, or that it does not exist), for `restore`.
   class(symbols_object), intent(in)  :: self  !< Symbols.
   character(len=*),      intent(in)  :: name  !< Variable name.
   type(saved_variable),  intent(out) :: saved !< State.
   integer(I4P)                       :: k     !< Index.

   saved%name = name
   k = self%variable_index(name)
   saved%found = k > 0_I4P
   if (saved%found) saved%v = self%variables(k)%v
   endsubroutine save_variable

   pure subroutine restore(self, saved)
   !< Restore a variable kept by `save_variable`: its value, or remove it if it did not exist.
   class(symbols_object), intent(inout) :: self  !< Symbols.
   type(saved_variable),  intent(in)    :: saved !< State.
   type(user_variable), allocatable     :: kept(:) !< Variables but the removed one.
   integer(I4P)                         :: k     !< Index.
   integer(I4P)                         :: j     !< Counter.

   if (saved%found) then
      call self%store(saved%name, saved%v)
      return
   endif
   k = self%variable_index(saved%name)
   if (k == 0_I4P) return
   ! by a push loop into another variable: nvfortran 26.9 corrupts `list = list(...)` of items holding deferred-length
   ! characters
   allocate(kept(0))
   do j = 1_I4P, size(self%variables, kind=I4P)
      if (j /= k) call push(kept, self%variables(j))
   enddo
   call move_alloc(kept, self%variables)
   endsubroutine restore

   pure subroutine remove(self, name)
   !< Forget the variable `name`, if it exists.
   class(symbols_object), intent(inout) :: self  !< Symbols.
   character(len=*),      intent(in)    :: name  !< Variable name.
   type(saved_variable)                 :: none  !< A variable that did not exist.

   type(user_array), allocatable        :: kept(:) !< Arrays but the removed one.
   integer(I4P)                         :: k     !< Index.
   integer(I4P)                         :: j     !< Counter.

   none%name = name
   none%found = .false.
   call self%restore(none)
   k = self%array_index(name)
   if (k == 0_I4P) return
   allocate(kept(0))
   do j = 1_I4P, size(self%arrays, kind=I4P)
      if (j /= k) call push(kept, self%arrays(j))
   enddo
   call move_alloc(kept, self%arrays)
   endsubroutine remove

   pure subroutine remove_prefix(self, prefix)
   !< Forget every variable whose name starts with `prefix` (gnuplot `undefine prefix*`).
   class(symbols_object), intent(inout) :: self    !< Symbols.
   character(len=*),      intent(in)    :: prefix  !< Name prefix.
   type(user_variable), allocatable     :: kept(:) !< Variables kept.
   type(user_array), allocatable        :: arrays(:) !< Arrays kept.
   integer(I4P)                         :: k       !< Counter.

   if (allocated(self%arrays)) then
      allocate(arrays(0))
      do k = 1_I4P, size(self%arrays, kind=I4P)
         if (index(self%arrays(k)%name, prefix) == 1) cycle
         call push(arrays, self%arrays(k))
      enddo
      call move_alloc(arrays, self%arrays)
   endif
   if (.not. allocated(self%variables)) return
   allocate(kept(0))
   do k = 1_I4P, size(self%variables, kind=I4P)
      if (index(self%variables(k)%name, prefix) == 1) cycle
      call push(kept, self%variables(k))
   enddo
   call move_alloc(kept, self%variables)
   endsubroutine remove_prefix

   pure subroutine string_of(self, name, text, found)
   !< Value of the string variable `name`; `found` false (and `text` empty) if there is none or it is a number.
   class(symbols_object),         intent(in)  :: self  !< Symbols.
   character(len=*),              intent(in)  :: name  !< Variable name.
   character(len=:), allocatable, intent(out) :: text  !< Value.
   logical,                       intent(out) :: found !< A string variable found.
   integer(I4P)                               :: k     !< Index.

   text = ''
   k = self%variable_index(name)
   found = k > 0_I4P
   if (.not. found) return
   found = self%variables(k)%v%is_string
   if (found) text = self%variables(k)%v%s
   endsubroutine string_of

   pure subroutine put(self, name, v)
   !< Set the variable `name` to the typed value `v`, creating it: an assignment run by an expression (`host_store`).
   class(symbols_object), intent(inout) :: self !< Symbols.
   character(len=*),      intent(in)    :: name !< Variable name.
   type(value_object),    intent(in)    :: v    !< Value.

   call self%store(name, v)
   endsubroutine put

   pure subroutine get(self, name, v, found)
   !< Typed value of the variable `name`, `found` false (and `v` empty) if none.
   class(symbols_object), intent(in)  :: self  !< Symbols.
   character(len=*),      intent(in)  :: name  !< Variable name.
   type(value_object),    intent(out) :: v     !< Value.
   logical,               intent(out) :: found !< A variable of that name.
   integer(I4P)                       :: k     !< Index.

   v = value_object()
   k = self%variable_index(name)
   found = k > 0_I4P
   if (found) v = self%variables(k)%v
   endsubroutine get

   pure subroutine store(self, name, v)
   !< Set the variable `name` to `v`, creating it (by components: nvfortran 26.9 corrupts constructors of types holding
   !< deferred-length characters).
   class(symbols_object), intent(inout) :: self !< Symbols.
   character(len=*),      intent(in)    :: name !< Variable name.
   type(value_object),    intent(in)    :: v    !< Value.
   type(user_variable)                  :: item !< New variable.
   integer(I4P)                         :: k    !< Index.

   if (.not. allocated(self%variables)) allocate(self%variables(0))
   k = self%variable_index(name)
   if (k > 0_I4P) then
      self%variables(k)%v = v
      self%variables(k)%block = .false.
   else
      item%name = name
      item%v = v
      call push(self%variables, item)
   endif
   endsubroutine store

   pure subroutine define_block(self, name, body)
   !< gnuplot 6.0 `function $name << EOF ... EOF`: the function block `name`, its body the lines `body`.
   class(symbols_object), intent(inout) :: self !< Symbols.
   character(len=*),      intent(in)    :: name !< Block name, `$f`.
   character(len=*),      intent(in)    :: body !< Its lines, each ended by a new line.

   call self%store(name, string_value(body))
   self%variables(self%variable_index(name))%block = .true.
   endsubroutine define_block

   pure function is_block(self, name) result(yes)
   !< Whether `name` is a function block.
   class(symbols_object), intent(in) :: self !< Symbols.
   character(len=*),      intent(in) :: name !< Name.
   logical                           :: yes  !< A function block.
   integer(I4P)                      :: k    !< Variable index.

   yes = .false.
   k = self%variable_index(name)
   if (k > 0_I4P) yes = self%variables(k)%block
   endfunction is_block

   pure subroutine value_of(self, name, v, found, is_int)
   !< Value of the variable `name` (real), `found` false (and NaN) if none; `is_int` whether an integer.
   class(symbols_object), intent(in)            :: self   !< Symbols.
   character(len=*),      intent(in)            :: name   !< Variable name.
   real(R8P),             intent(out)           :: v      !< Value.
   logical,               intent(out)           :: found  !< Variable found.
   logical,               intent(out), optional :: is_int !< Integer value.
   integer(I4P)                                 :: k      !< Index.

   v = ieee_value(1.0_R8P, ieee_quiet_nan)
   if (present(is_int)) is_int = .false.
   k = self%variable_index(name)
   found = k > 0_I4P
   if (.not. found) return
   if (self%variables(k)%v%is_string) then
      ! a string variable: its leading number, NaN if none
      block
         type(value_object) :: number !< Its number.
         logical            :: ok     !< A number read.
         integer(I4P)       :: err    !< Type error.

         number = self%variables(k)%v
         ok = .true.
         call numeric(number, ok, err)
         if (ok) v = real_of(number)
         if (present(is_int)) is_int = ok .and. number%is_int
      endblock
      return
   endif
   v = real_of(self%variables(k)%v)
   if (present(is_int)) is_int = self%variables(k)%v%is_int
   endsubroutine value_of

   recursive subroutine declare_array(self, name, size_text, items, iostat, iomsg, degrees, host)
   !< gnuplot `array name[size_text]`, its elements without a value, or with the values of the constant expressions
   !< `items` (`array A[3] = [1, 2, 3]`, `array A = [...]`, `size_text` empty: the items' number). A redeclaration
   !< replaces the array; a variable of the name is removed.
   class(symbols_object),         intent(inout), target :: self     !< Symbols.
   character(len=*),              intent(in)           :: name     !< Array name.
   character(len=*),              intent(in)           :: size_text !< Size expression, empty for the items' number.
   character(len=*),              intent(in), optional :: items(:) !< Element expressions.
   integer(I4P),                  intent(out)          :: iostat   !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg    !< Error message.
   logical,                       intent(in), optional :: degrees  !< Angles in degrees.
   class(expression_host),        intent(inout), optional :: host    !< Interpreter (see `expression_host`).
   type(user_array)                                    :: a        !< New array.
   type(value_object)                                  :: v        !< Value.
   real(R8P)                                           :: r        !< Size.
   integer(I4P)                                        :: n        !< Size.
   integer(I4P)                                        :: k        !< Counter.

   call check_name(name, iostat, iomsg)
   if (iostat /= 0_I4P) return
   if (len_trim(size_text) > 0) then
      call self%constant(size_text, r, iostat, iomsg, degrees=degrees, host=host)
      if (iostat /= 0_I4P) return
      if (r < 0.0_R8P .or. r > real(huge(1_I4P), R8P)) then
         iostat = 1_I4P
         iomsg = 'array '//name//': a size of 0 or more is expected'
         return
      endif
      n = int(r, I4P)
   elseif (present(items)) then
      n = size(items, kind=I4P)
   else
      iostat = 1_I4P
      iomsg = 'array '//name//': a size [N] or the elements = [...] are expected'
      return
   endif
   if (present(items)) then
      if (size(items) > n) then
         iostat = 1_I4P
         iomsg = 'array '//name//': more elements than its size'
         return
      endif
   endif
   allocate(a%list%items(n), a%list%set(n))
   a%list%set = .false.
   if (present(items)) then
      do k = 1_I4P, size(items, kind=I4P)
         call self%evaluate_constant(items(k), v, iostat, iomsg, degrees, host=host)
         if (iostat /= 0_I4P) then
            iomsg = 'array '//name//': '//iomsg
            return
         endif
         a%list%items(k) = v
         a%list%set(k) = .true.
      enddo
   endif
   a%name = name
   call self%remove(name)
   if (.not. allocated(self%arrays)) allocate(self%arrays(0))
   call push(self%arrays, a)
   endsubroutine declare_array

   recursive subroutine assign_element(self, name, index_text, text, iostat, iomsg, degrees, host)
   !< gnuplot `name[index_text] = text`: the element of the array set to the value of the expression now.
   class(symbols_object),         intent(inout), target :: self       !< Symbols.
   character(len=*),              intent(in)           :: name       !< Array name.
   character(len=*),              intent(in)           :: index_text !< Index expression.
   character(len=*),              intent(in)           :: text       !< Value expression.
   integer(I4P),                  intent(out)          :: iostat     !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg      !< Error message.
   logical,                       intent(in), optional :: degrees    !< Angles in degrees.
   class(expression_host),        intent(inout), optional :: host    !< Interpreter (see `expression_host`).
   type(value_object)                                  :: v          !< Value.
   type(value_object)                                  :: at         !< Index value.
   integer(I8P)                                        :: i          !< Index.
   integer(I4P)                                        :: k          !< Array index.
   logical                                             :: found      !< A numeric index.

   k = self%array_index(name)
   if (k == 0_I4P) then
      iostat = 1_I4P
      iomsg = name//' is not an array (array '//name//'[N] declares one)'
      return
   endif
   call self%evaluate_constant(index_text, at, iostat, iomsg, degrees, host=host)
   if (iostat /= 0_I4P) return
   call index_of(at, i, found)
   if (.not. found) then
      iostat = 1_I4P
      iomsg = 'array index of '//name//' is not a number: '//index_text
      return
   endif
   if (i < 1_I8P .or. i > size(self%arrays(k)%list%items, kind=I8P)) then
      iostat = 1_I4P
      iomsg = 'array index out of range: '//name//'['//index_text//']'
      return
   endif
   call self%evaluate_constant(text, v, iostat, iomsg, degrees, host=host)
   if (iostat /= 0_I4P) return
   self%arrays(k)%list%items(i) = v
   self%arrays(k)%list%set(i) = .true.
   endsubroutine assign_element

   pure subroutine set_element(self, name, i, v, ok)
   !< Set element `i` of the array `name` to the typed value `v`, `ok` false if no such array or `i` is out of range.
   class(symbols_object), intent(inout) :: self !< Symbols.
   character(len=*),      intent(in)    :: name !< Array name.
   integer(I8P),          intent(in)    :: i    !< Element.
   type(value_object),    intent(in)    :: v    !< Value.
   logical,               intent(out)   :: ok   !< Set.
   integer(I4P)                         :: k    !< Array index.

   k = self%array_index(name)
   ok = k > 0_I4P
   if (ok) ok = i >= 1_I8P .and. i <= size(self%arrays(k)%list%items, kind=I8P)
   if (.not. ok) return
   self%arrays(k)%list%items(i) = v
   self%arrays(k)%list%set(i) = .true.
   endsubroutine set_element

   pure subroutine learn_assigned(self, e)
   !< The variables the expression `e` assigns (`name = value`) read at run time wherever compiled from now on, as
   !< those of a user function body: `using (Total = $2 + $3):($4 / Total)`.
   class(symbols_object),   intent(inout) :: self !< Symbols.
   type(expression_object), intent(in)    :: e    !< Compiled expression.
   integer(I4P)                           :: k    !< Store counter.
   integer(I4P)                           :: c    !< Instruction counter.

   if (.not. allocated(e%stores) .or. .not. allocated(e%code)) return
   if (.not. allocated(self%assigned)) allocate(self%assigned(0))
   do c = 1_I4P, size(e%code, kind=I4P)
      if (e%code(c)%op /= OP_ASSIGN) cycle
      k = e%code(c)%arg
      if (k < 1_I4P .or. k > size(e%stores, kind=I4P)) cycle
      if (.not. any_name(self%assigned, e%stores(k)%text)) call push_name(self%assigned, e%stores(k))
   enddo
   endsubroutine learn_assigned

   pure subroutine get_element(self, name, i, v, found, set)
   !< Typed value of element `i` of the array `name`, `found` false if no such array or `i` is out of range, `set`
   !< false if the element has no value.
   class(symbols_object), intent(in)  :: self  !< Symbols.
   character(len=*),      intent(in)  :: name  !< Array name.
   integer(I8P),          intent(in)  :: i     !< Element.
   type(value_object),    intent(out) :: v     !< Value.
   logical,               intent(out) :: found !< In range.
   logical,               intent(out) :: set   !< With a value.
   integer(I4P)                       :: k     !< Array index.

   v = value_object()
   set = .false.
   k = self%array_index(name)
   found = k > 0_I4P
   if (found) found = i >= 1_I8P .and. i <= size(self%arrays(k)%list%items, kind=I8P)
   if (.not. found) return
   set = self%arrays(k)%list%set(i)
   if (set) v = self%arrays(k)%list%items(i)
   endsubroutine get_element

   recursive subroutine evaluate_constant(self, text, v, iostat, iomsg, degrees, undefined, host)
   !< Typed value of the constant expression `text`: columns, undefined values and type errors are errors; with
   !< `undefined` gnuplot's undefined value is not (`v%is_undef`, a function block's `return A[9]`).
   class(symbols_object),         intent(in), target   :: self    !< Symbols.
   character(len=*),              intent(in)           :: text    !< Expression.
   type(value_object),            intent(out)          :: v       !< Value.
   integer(I4P),                  intent(out)          :: iostat  !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg   !< Error message.
   logical,                       intent(in), optional :: degrees !< Angles in degrees.
   logical,                       intent(in), optional :: undefined !< gnuplot's undefined value accepted.
   class(expression_host),        intent(inout), optional :: host    !< Interpreter (see `expression_host`).
   type(expression_object)                             :: e       !< Compiled expression.
   logical                                             :: defined !< Defined.
   integer(I4P)                                        :: error   !< Type error.

   call e%compile(text, iostat, iomsg, degrees=degrees, symbols=self)
   if (iostat /= 0_I4P) return
   if (any(e%code%op == OP_COLUMN) .or. any(e%code%op == OP_COLUMN_OF) .or. size(e%names) > 0) then
      iostat = 1_I4P
      iomsg = 'columns are only valid in using, not in "'//text//'"'
      return
   endif
   call run(e, [real(R8P) ::], 0_I4P, v, defined, error, host=host)
   if (.not. defined .and. error == E_UNDEF .and. present(undefined)) then
      if (undefined) then
         v%is_undef = .true.
         return
      endif
   endif
   if (.not. defined) then
      iostat = 1_I4P
      if (error /= E_NONE) then
         iomsg = error_text(error, host)//': '//text
      else
         iomsg = 'undefined value: '//text
      endif
   endif
   endsubroutine evaluate_constant

   pure subroutine set_array(self, name, texts)
   !< Set the array `name` to the strings `texts` (gnuplot's `ARGV`), replacing it. The name is not checked.
   class(symbols_object), intent(inout) :: self     !< Symbols.
   character(len=*),      intent(in)    :: name     !< Array name.
   character(len=*),      intent(in)    :: texts(:) !< Elements, trailing blanks dropped.
   type(user_array)                     :: a        !< New array.
   integer(I4P)                         :: k        !< Counter.

   allocate(a%list%items(size(texts)), a%list%set(size(texts)))
   do k = 1_I4P, size(texts, kind=I4P)
      a%list%items(k) = string_value(trim(texts(k)))
   enddo
   a%list%set = .true.
   a%name = name
   call self%remove(name)
   if (.not. allocated(self%arrays)) allocate(self%arrays(0))
   call push(self%arrays, a)
   endsubroutine set_array

   pure subroutine save_array(self, name, saved)
   !< The state of the array `name` (its elements, or that it does not exist), for `restore_array`.
   class(symbols_object), intent(in)  :: self  !< Symbols.
   character(len=*),      intent(in)  :: name  !< Array name.
   type(saved_array),     intent(out) :: saved !< State.
   integer(I4P)                       :: k     !< Index.

   saved%a%name = name
   k = self%array_index(name)
   saved%found = k > 0_I4P
   if (saved%found) saved%a%list = self%arrays(k)%list
   endsubroutine save_array

   pure subroutine restore_array(self, saved)
   !< Restore an array kept by `save_array`: its elements, or remove it if it did not exist.
   class(symbols_object), intent(inout) :: self  !< Symbols.
   type(saved_array),     intent(in)    :: saved !< State.

   call self%remove(saved%a%name)
   if (.not. saved%found) return
   if (.not. allocated(self%arrays)) allocate(self%arrays(0))
   call push(self%arrays, saved%a)
   endsubroutine restore_array

   pure subroutine datablock_names(self, names)
   !< Names of the datablocks (the variables named `$NAME`).
   class(symbols_object),         intent(in)  :: self     !< Symbols.
   character(len=:), allocatable, intent(out) :: names(:) !< Names, blank padded.
   integer(I4P)                               :: width    !< Longest name.
   integer(I4P)                               :: n        !< Datablocks.
   integer(I4P)                               :: k        !< Counter.

   width = 1_I4P
   n = 0_I4P
   if (allocated(self%variables)) then
      do k = 1_I4P, size(self%variables, kind=I4P)
         if (self%variables(k)%name(1:1) /= '$') cycle
         n = n + 1_I4P
         width = max(width, len(self%variables(k)%name, kind=I4P))
      enddo
   endif
   allocate(character(len=width) :: names(n))
   n = 0_I4P
   if (allocated(self%variables)) then
      do k = 1_I4P, size(self%variables, kind=I4P)
         if (self%variables(k)%name(1:1) /= '$') cycle
         n = n + 1_I4P
         names(n) = self%variables(k)%name
      enddo
   endif
   endsubroutine datablock_names

   pure function is_array(self, name) result(yes)
   !< Whether `name` is an array.
   class(symbols_object), intent(in) :: self !< Symbols.
   character(len=*),      intent(in) :: name !< Name.
   logical                           :: yes  !< An array.

   yes = self%array_index(name) > 0_I4P
   endfunction is_array

   pure function array_size(self, name) result(n)
   !< Size of the array `name`, 0 if there is none.
   class(symbols_object), intent(in) :: self !< Symbols.
   character(len=*),      intent(in) :: name !< Name.
   integer(I4P)                      :: n    !< Size.
   integer(I4P)                      :: k    !< Array index.

   n = 0_I4P
   k = self%array_index(name)
   if (k > 0_I4P) n = size(self%arrays(k)%list%items, kind=I4P)
   endfunction array_size

   pure function array_text(self, name) result(text)
   !< The array `name` as gnuplot's `print` shows it: `[1,2.5,"x",]` (strings quoted, an element without a value
   !< empty); empty if there is no such array.
   class(symbols_object), intent(in) :: self !< Symbols.
   character(len=*),      intent(in) :: name !< Array name.
   character(len=:), allocatable     :: text !< Text.
   integer(I4P)                      :: k    !< Array index.

   text = ''
   k = self%array_index(name)
   if (k > 0_I4P) text = list_text(self%arrays(k)%list)
   endfunction array_text

   recursive subroutine array_value(self, text, list, found, iostat, iomsg, degrees, host)
   !< The elements of `text` if it is an array, `A`, or a slice, `A[i:j]` (gnuplot 6.0: ends known now, an empty or `*`
   !< end the first or the last element, clamped, `[]` when empty); `found` false for anything else (`A[i]`, `A + 1`).
   class(symbols_object),         intent(in), target   :: self    !< Symbols.
   character(len=*),              intent(in)           :: text    !< Expression.
   type(value_list),              intent(out)          :: list    !< Elements.
   logical,                       intent(out)          :: found   !< An array or a slice.
   integer(I4P),                  intent(out)          :: iostat  !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg   !< Error message.
   logical,                       intent(in), optional :: degrees !< Angles in degrees.
   class(expression_host),        intent(inout), optional :: host    !< Interpreter (see `expression_host`).
   character(len=*), parameter   :: NAME_CHARS = &
                                    UNAME_CHARS !< Name characters.
   character(len=:), allocatable :: t      !< Text, trimmed.
   character(len=:), allocatable :: inner  !< Between the brackets.
   character(len=:), allocatable :: part   !< An end.
   integer(I4P)                  :: e      !< End of the name.
   integer(I4P)                  :: k      !< Array index.
   integer(I4P)                  :: j      !< Character counter.
   integer(I4P)                  :: nest   !< Bracket nesting.
   integer(I4P)                  :: colon  !< The top-level colon.
   integer(I8P)                  :: ends(2) !< First and last index.
   real(R8P)                     :: r      !< An end.
   character(len=1)              :: quote  !< Open quote, blank if none.

   found = .false.
   iostat = 0_I4P
   iomsg = ''
   allocate(list%items(0), list%set(0))
   t = trim(adjustl(text))
   if (len(t) == 0) return
   e = verify(t, NAME_CHARS, kind=I4P)
   if (e > 0_I4P) then
      if (t(1:e - 1_I4P) == 'split' .and. t(e:e) == '(' .and. t(len(t):len(t)) == ')' .and. &
          closing(t, e) == len(t, kind=I4P)) then
         ! gnuplot 6.0 split("string" [, "separator"]), its arguments known now
         block
            type(value_object) :: args(2) !< String and separator.
            integer(I4P)       :: comma   !< The top-level comma, 0 if none.

            comma = top_comma(t(e + 1_I4P:len(t) - 1))
            args(2) = string_value(' ')
            if (comma == 0_I4P) then
               call self%evaluate_constant(t(e + 1_I4P:len(t) - 1), args(1), iostat, iomsg, degrees=degrees, host=host)
            else
               call self%evaluate_constant(t(e + 1_I4P:e + comma - 1_I4P), args(1), iostat, iomsg, degrees=degrees, &
                                            host=host)
               if (iostat == 0_I4P) call self%evaluate_constant(t(e + comma + 1_I4P:len(t) - 1), args(2), iostat, &
                                                                iomsg, degrees=degrees, host=host)
            endif
            if (iostat /= 0_I4P) return
            if (.not. (args(1)%is_string .and. args(2)%is_string)) then
               iostat = 1_I4P
               iomsg = 'split takes strings: split("string" [, "separator"])'
               return
            endif
            list = split_list(args(1)%s, args(2)%s)
            found = .true.
         endblock
         return
      endif
   endif
   if (e == 0_I4P) then
      k = self%array_index(t)
      if (k == 0_I4P) return
      list = self%arrays(k)%list
      found = .true.
      return
   endif
   if (t(e:e) /= '[' .or. t(len(t):len(t)) /= ']') return
   k = self%array_index(t(1:e - 1_I4P))
   if (k == 0_I4P) return
   inner = t(e + 1_I4P:len(t) - 1)
   ! the colon at the top level of the brackets, outside quotes; a bracket closing early means A[i] + B[j]
   nest = 0_I4P
   colon = 0_I4P
   quote = ' '
   do j = 1_I4P, len(inner, kind=I4P)
      if (quote /= ' ') then
         if (inner(j:j) == quote) quote = ' '
         cycle
      endif
      select case (inner(j:j))
      case ('"', "'")
         quote = inner(j:j)
      case ('(', '[')
         nest = nest + 1_I4P
      case (')', ']')
         nest = nest - 1_I4P
         if (nest < 0_I4P) return
      case (':')
         if (nest == 0_I4P .and. colon == 0_I4P) colon = j
      endselect
   enddo
   if (colon == 0_I4P) return
   associate(items => self%arrays(k)%list%items)
      ends = [1_I8P, size(items, kind=I8P)]
   endassociate
   do j = 1_I4P, 2_I4P
      if (j == 1_I4P) then
         part = trim(adjustl(inner(1:colon - 1_I4P)))
      else
         part = trim(adjustl(inner(colon + 1_I4P:)))
      endif
      if (len(part) == 0 .or. part == '*') cycle
      call self%constant(part, r, iostat, iomsg, degrees=degrees, host=host)
      if (iostat /= 0_I4P) return
      if (abs(r) > real(huge(1_I4P), R8P)) r = sign(real(huge(1_I4P), R8P), r)
      ends(j) = int(r, I8P)
   enddo
   list = slice_list(self%arrays(k)%list, ends(1), ends(2))
   found = .true.
   endsubroutine array_value

   pure subroutine store_array(self, name, list, iostat, iomsg)
   !< Set the array `name` to the elements `list` (gnuplot's `B = A[2:3]`), replacing a variable or an array of the name.
   class(symbols_object),         intent(inout) :: self   !< Symbols.
   character(len=*),              intent(in)    :: name   !< Array name.
   type(value_list),              intent(in)    :: list   !< Elements.
   integer(I4P),                  intent(out)   :: iostat !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg  !< Error message.
   type(user_array)                             :: a      !< New array.

   call check_name(name, iostat, iomsg)
   if (iostat /= 0_I4P) return
   a%list = list
   a%name = name
   call self%remove(name)
   if (.not. allocated(self%arrays)) allocate(self%arrays(0))
   call push(self%arrays, a)
   endsubroutine store_array

   pure function defined(self, name) result(yes)
   !< Whether `name` is a user variable, an array, or one of gnuplot's predefined `pi` and `NaN`.
   class(symbols_object), intent(in) :: self !< Symbols.
   character(len=*),      intent(in) :: name !< Name.
   logical                           :: yes  !< Defined.

   yes = self%variable_index(name) > 0_I4P .or. self%array_index(name) > 0_I4P .or. name == 'pi' .or. name == 'NaN'
   endfunction defined

   pure function array_data(self, name) result(text)
   !< The array `name` as data lines (gnuplot's `plot A`): the index, then the value (a string quoted, `NaN` for an
   !< element without a value); empty if there is no such array.
   class(symbols_object), intent(in) :: self !< Symbols.
   character(len=*),      intent(in) :: name !< Array name.
   character(len=:), allocatable     :: text !< Data lines.
   integer(I4P)                      :: k    !< Array index.
   integer(I4P)                      :: j    !< Element counter.

   text = ''
   k = self%array_index(name)
   if (k == 0_I4P) return
   associate(list => self%arrays(k)%list)
      do j = 1_I4P, size(list%items, kind=I4P)
         text = text//int_str(int(j, I8P))//' '
         if (.not. list%set(j)) then
            text = text//'NaN'
         elseif (list%items(j)%is_string) then
            text = text//'"'//list%items(j)%s//'"'
         elseif (list%items(j)%is_int) then
            text = text//int_str(list%items(j)%i)
         else
            text = text//gnuplot_real(list%items(j)%r)
         endif
         text = text//new_line('a')
      enddo
   endassociate
   endfunction array_data

   pure function array_index(self, name) result(k)
   !< Index of the array `name`, 0 if none.
   class(symbols_object), intent(in) :: self !< Symbols.
   character(len=*),      intent(in) :: name !< Name.
   integer(I4P)                      :: k    !< Index.

   if (allocated(self%arrays)) then
      do k = 1_I4P, size(self%arrays, kind=I4P)
         if (self%arrays(k)%name == name) return
      enddo
   endif
   k = 0_I4P
   endfunction array_index

   pure function variable_index(self, name) result(k)
   !< Index of the variable `name`, 0 if none.
   class(symbols_object), intent(in) :: self !< Symbols.
   character(len=*),      intent(in) :: name !< Name.
   integer(I4P)                      :: k    !< Index.

   if (allocated(self%variables)) then
      do k = 1_I4P, size(self%variables, kind=I4P)
         if (self%variables(k)%name == name) return
      enddo
   endif
   k = 0_I4P
   endfunction variable_index

   pure function function_index(self, name) result(k)
   !< Index of the function `name`, 0 if none.
   class(symbols_object), intent(in) :: self !< Symbols.
   character(len=*),      intent(in) :: name !< Name.
   integer(I4P)                      :: k    !< Index.

   if (allocated(self%functions)) then
      do k = 1_I4P, size(self%functions, kind=I4P)
         if (self%functions(k)%name == name) return
      enddo
   endif
   k = 0_I4P
   endfunction function_index

   recursive function evaluate(self, row, point, cells, heads, place, real_part, host) result(v)
   !< Value on a data row: `row` holds its cells (NaN if missing), `point` is its point number (column 0).
   !<
   !< `cells` are the texts of the row cells (`strcol`), `heads` those of the first row of its dataset (`columnhead`),
   !< `place` its block within the dataset and its dataset (the pseudo-columns -1 and -2), all from 0; without them
   !< those functions and pseudo-columns are undefined. A complex value is undefined, or its real part with `real_part`
   !< (gnuplot's fit). `host` runs the function blocks and keeps the variables the expression assigns (see
   !< `expression_host`).
   !<
   !< NaN if undefined. Every floating point operation is checked beforehand, so no IEEE exception is raised.
   class(expression_object), intent(in)           :: self     !< Expression.
   real(R8P),                intent(in)           :: row(:)   !< Row cells.
   integer(I4P),             intent(in)           :: point    !< Point number.
   type(name_object),        intent(in), optional :: cells(:) !< Row cell texts.
   type(name_object),        intent(in), optional :: heads(:) !< Header cell texts of the row's dataset.
   integer(I4P),             intent(in), optional :: place(2) !< Block within the dataset and dataset, from 0.
   logical,                  intent(in), optional :: real_part !< A complex value's real part, not undefined.
   class(expression_host),   intent(inout), optional :: host  !< Interpreter.
   real(R8P)                                      :: v        !< Value.
   type(value_object)                             :: top      !< Typed value.
   logical                                        :: defined  !< Defined.
   integer(I4P)                                   :: err      !< Type error.

   v = ieee_value(1.0_R8P, ieee_quiet_nan)
   ! a time field: its plain column read with the time format
   if (allocated(self%timefmt) .and. present(cells)) then
      if (size(self%code) == 1) then
         if (self%code(1)%op == OP_COLUMN .and. self%code(1)%arg >= 1_I4P) then
            if (self%code(1)%arg <= size(cells, kind=I4P)) v = cells_time(cells, self%code(1)%arg, self%timefmt)
            return
         endif
      endif
   endif
   call run(self, row, point, top, defined, cells=cells, heads=heads, place=place, host=host)
   if (defined .and. top%is_string) call numeric(top, defined, err)
   if (defined) then
      ! a complex value: undefined beyond gnuplot's `set zero`, unless its real part is asked
      if (abs(top%im) > ZERO_IMAG .and. .not. present_true(real_part)) then
         defined = .false.
      else
         v = real_of(top)
      endif
   endif
   endfunction evaluate

   pure function cells_time(cells, c, format) result(t)
   !< The time `format` reads from cell `c` on, the following cells joined by a blank as many times as the format has
   !< blanks (a time `2024-03-01 10:00` spans two whitespace separated cells, as gnuplot reads it); NaN if it does not
   !< match.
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

   pure subroutine set_time(self, timefmt)
   !< Make the field a time field: a plain column is read with `timefmt` (empty: a number again).
   class(expression_object), intent(inout) :: self    !< Expression.
   character(len=*),         intent(in)    :: timefmt !< Time format.

   if (len(timefmt) == 0) then
      if (allocated(self%timefmt)) deallocate(self%timefmt)
   else
      self%timefmt = timefmt
   endif
   endsubroutine set_time

   recursive function evaluate_text(self, row, point, cells, heads, place, host) result(text)
   !< Text on a data row (arguments as `evaluate`), as gnuplot's label and tick label fields: a string value as it is;
   !< a number, the text of the first column the expression reads (gnuplot's `using 1:2:($2*2) with labels` writes
   !< the text of column 2), or the number as `%g` if it reads none; empty if undefined.
   class(expression_object), intent(in)           :: self     !< Expression.
   real(R8P),                intent(in)           :: row(:)   !< Row cells.
   integer(I4P),             intent(in)           :: point    !< Point number.
   type(name_object),        intent(in), optional :: cells(:) !< Row cell texts.
   type(name_object),        intent(in), optional :: heads(:) !< Header cell texts of the row's dataset.
   integer(I4P),             intent(in), optional :: place(2) !< Block within the dataset and dataset, from 0.
   class(expression_host),   intent(inout), optional :: host  !< Interpreter.
   character(len=:), allocatable                  :: text     !< Text.
   type(value_object)                             :: top      !< Typed value.
   logical                                        :: defined  !< Defined.
   integer(I4P)                                   :: c        !< First column read.

   text = ''
   ! a plain column: its text, a number or not
   c = self%plain_column()
   if (c > 0_I4P .and. present(cells)) then
      if (c <= size(cells, kind=I4P)) text = cells(c)%text
      return
   endif
   call run(self, row, point, top, defined, cells=cells, heads=heads, place=place, host=host)
   if (.not. defined) return
   if (top%is_string) then
      text = top%s
      return
   endif
   c = self%first_column()
   if (c > 0_I4P .and. present(cells)) then
      if (c <= size(cells, kind=I4P)) text = cells(c)%text
   elseif (top%is_int) then
      text = c_integer('', 0_I4P, -1_I4P, 'd', top%i)
   else
      text = c_real('', 0_I4P, -1_I4P, 'g', top%r)
   endif
   endfunction evaluate_text

   recursive subroutine table_cell(self, row, point, text, is_string, cells, heads, place, host)
   !< A field of gnuplot's `plot ... with table` on a data row (arguments as `evaluate`): a string as it is, a number
   !< as `%g`, `nan` if undefined.
   class(expression_object),      intent(in)           :: self      !< Expression.
   real(R8P),                     intent(in)           :: row(:)    !< Row cells.
   integer(I4P),                  intent(in)           :: point     !< Point number.
   character(len=:), allocatable, intent(out)          :: text      !< Text.
   logical,                       intent(out)          :: is_string !< A string value.
   type(name_object),             intent(in), optional :: cells(:)  !< Row cell texts.
   type(name_object),             intent(in), optional :: heads(:)  !< Header cell texts of the row's dataset.
   integer(I4P),                  intent(in), optional :: place(2)  !< Block within the dataset and dataset, from 0.
   class(expression_host),        intent(inout), optional :: host   !< Interpreter.
   type(value_object)                                  :: top       !< Typed value.
   logical                                             :: defined   !< Defined.

   is_string = .false.
   text = 'nan'
   call run(self, row, point, top, defined, cells=cells, heads=heads, place=place, host=host)
   if (.not. defined) return
   if (top%is_string) then
      text = top%s
      is_string = .true.
   elseif (ieee_is_nan(real_of(top))) then
      text = 'nan'
   else
      text = c_real('', 0_I4P, -1_I4P, 'g', real_of(top))
   endif
   endsubroutine table_cell

   elemental function uses_text(self) result(uses)
   !< Whether the expression reads the texts of the row cells (`strcol`), which the data must then keep.
   class(expression_object), intent(in) :: self !< Expression.
   logical                              :: uses !< Cell texts read.

   uses = allocated(self%timefmt)
   if (allocated(self%code)) uses = uses .or. any(self%code%op == OP_STRCOL) .or. any(self%code%op == OP_TIMECOLUMN)
   endfunction uses_text

   recursive subroutine run(self, row, point, top, defined, error, cells, heads, place, host)
   !< Run the stack code on a data row: `top` is the typed value, `defined` false if undefined; `error` the type error
   !< that made it undefined (E_NONE if none: a missing cell, a domain error); `cells`, `heads`, `place` as `evaluate`.
   class(expression_object), intent(in)            :: self                 !< Expression.
   real(R8P),                intent(in)            :: row(:)               !< Row cells.
   integer(I4P),             intent(in)            :: point                !< Point number.
   type(value_object),       intent(out)           :: top                  !< Value.
   logical,                  intent(out)           :: defined              !< Defined.
   integer(I4P),             intent(out), optional :: error                !< Type error.
   type(name_object),        intent(in),  optional :: cells(:)             !< Row cell texts.
   type(name_object),        intent(in),  optional :: heads(:)             !< Header cell texts of the dataset.
   integer(I4P),             intent(in),  optional :: place(2)             !< Block within the dataset and dataset.
   class(expression_host),   intent(inout), optional :: host               !< Interpreter (see `expression_host`).
   type(value_object)             :: stack(max(1_I4P, self%depth)) !< Operand stack.
   type(value_object)             :: result                         !< Operation result.
   integer(I8P)                   :: c                              !< Column number.
   integer(I4P)                   :: pc                             !< Next instruction.
   integer(I4P)                   :: sp                             !< Stack top.
   integer(I4P)                   :: n                              !< Arguments of a call.
   integer(I4P)                   :: err                            !< Type error.
   logical                        :: ok                             !< Defined.
   integer(I4P)                   :: fp                             !< Frame: slot before the arguments of a call.
   integer(I4P)                   :: level                          !< Nested user function calls (gnuplot's depth).
   integer(I4P)                   :: calls                          !< Active recursive calls.
   integer(I4P)                   :: back(3, merge(MAX_CALLS, 0_I4P, self%recursive)) !< Their return: pc, fp, level.
   character(len=:), allocatable  :: message                        !< A function block's error.
   integer(I4P)                   :: mode                           !< Integer overflow handling (the host's).
   integer(I8P)                   :: seeds(2)                       !< rand's seeds (the host's, kept after).

   top = value_object()
   defined = .false.
   mode = OVERFLOW_FLOAT
   seeds = 1234567890_I8P
   if (present(host)) then
      mode = host%overflow_mode
      seeds = host%rand_seeds
   endif
   fp = 0_I4P
   level = 0_I4P
   calls = 0_I4P
   if (present(error)) error = E_NONE
   err = E_NONE
   sp = 0_I4P
   pc = 1_I4P
   ok = .true.
   do while (pc <= size(self%code, kind=I4P))
      associate(instruction => self%code(pc))
         pc = pc + 1_I4P
         ! gnuplot's undefined value only passes along: an operation on it is an error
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
            ! a name not resolved against a header: no column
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
            if (self%degrees .and. instruction%op == OP_ATAN2 .and. ok) result%r = result%r * (180.0_R8P / PI)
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
            elseif (self%degrees) then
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
            associate(list => self%lists(instruction%arg))
               call index_of(stack(sp), c, ok)
               if (.not. ok) then
                  err = E_NONNUMERIC
               elseif (c < 1_I8P .or. c > size(list%items, kind=I8P)) then
                  ok = .false.
                  err = E_INDEX
               elseif (.not. list%set(c)) then
                  ! an element without a value: gnuplot's undefined value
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
               ! gnuplot's palette(z): the interpreter's current palette and color axis
               if (stack(sp)%is_string) call numeric(stack(sp), ok, err)
               if (ok) then
                  block
                     real(R8P) :: packed !< The color.

                     call host%host_palette(real_of(stack(sp)), packed)
                     stack(sp) = int_value(int(packed, I8P))
                  endblock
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
               call host%host_block(self%blocks(instruction%arg)%text, stack(sp - n + 1_I4P:sp), result, ok, message)
               if (.not. ok .and. len(message) > 0) then
                  err = E_BLOCK
                  host%block_message = message
               elseif (.not. ok) then
                  ! no return: gnuplot's undefined value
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
            if (present(host)) call host%host_store(self%stores(instruction%arg)%text, stack(sp))
         case (OP_VOXEL)
            block
               real(R8P) :: q(3)  !< The point.
               real(R8P) :: v     !< The value.
               logical   :: found !< A grid active.

               if (stack(sp - 2_I4P)%is_string) call numeric(stack(sp - 2_I4P), ok, err)
               if (stack(sp - 1_I4P)%is_string .and. ok) call numeric(stack(sp - 1_I4P), ok, err)
               if (stack(sp)%is_string .and. ok) call numeric(stack(sp), ok, err)
               if (ok) then
                  q = [real_of(stack(sp - 2_I4P)), real_of(stack(sp - 1_I4P)), real_of(stack(sp))]
                  found = .false.
                  if (present(host)) call host%host_voxel(q, v, found)
                  if (.not. found) then
                     ok = .false.
                     err = E_NOVOXEL
                  endif
               endif
               sp = sp - 2_I4P
               if (ok) stack(sp) = value_object(r=v)
            endblock
         case (OP_FETCH_ELEMENT)
            call index_of(stack(sp), c, ok)
            if (.not. ok) then
               err = E_NONNUMERIC
            else
               block
                  logical :: set !< With a value.

                  set = .false.
                  if (present(host)) call host%host_element_fetch(self%stores(instruction%arg)%text, c, stack(sp), ok, &
                                                                  set)
                  if (.not. ok) then
                     err = E_INDEX
                  elseif (.not. set) then
                     stack(sp) = undefined_value()
                  endif
               endblock
            endif
         case (OP_ASSIGN_ELEMENT)
            call index_of(stack(sp - 1_I4P), c, ok)
            if (.not. ok) then
               err = E_NONNUMERIC
            else
               if (present(host)) call host%host_element_store(self%stores(instruction%arg)%text, c, stack(sp), ok)
               if (.not. ok) err = E_INDEX
            endif
            if (ok) then
               stack(sp - 1_I4P) = stack(sp)
               sp = sp - 1_I4P
            endif
         case (OP_FETCH)
            sp = sp + 1_I4P
            block
               logical :: found !< The variable has a value.

               found = .false.
               if (present(host)) call host%host_fetch(self%stores(instruction%arg)%text, stack(sp), found)
               if (.not. found) then
                  stack(sp) = instruction%v
                  if (instruction%calls == 0_I4P) then
                     ok = .false.
                     err = E_NOVAR
                  endif
               endif
            endblock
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
      !< Column `c` of the row; column 0 is the point number; a missing cell is undefined.
      integer(I8P),       intent(in)    :: c     !< Column.
      type(value_object), intent(out)   :: value !< Cell.
      logical,            intent(inout) :: ok    !< Defined.

      value = value_object()
      if (c == 0_I8P) then
         value%r = real(point, R8P)
      elseif (c >= 1_I8P .and. c <= size(row, kind=I8P)) then
         value%r = row(c)
         if (ieee_is_nan(value%r)) ok = .false.
      elseif ((c == -1_I8P .or. c == -2_I8P) .and. present(place)) then
         ! the pseudo-columns: -1 the block within the dataset, -2 the dataset (gnuplot's index), integers
         value = int_value(int(place(-c), I8P))
      else
         ok = .false.
      endif
      endsubroutine column

      pure subroutine column_text(value, ok)
      !< `strcol(value)`: the text of the column `value` numbers (a header name if a string), undefined if none.
      type(value_object), intent(inout) :: value !< Column number or name; its text.
      logical,            intent(inout) :: ok    !< Defined.
      integer(I8P)                      :: c     !< Column.
      integer(I4P)                      :: k     !< Header cell counter.

      c = -1_I8P
      if (value%is_string) then
         if (present(heads)) then
            do k = 1_I4P, size(heads, kind=I4P)
               if (heads(k)%text == value%s) then
                  c = k
                  exit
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
      !< `timecolumn(value, format)`: the column `value` numbers read as a time with `format` (the cells after it
      !< joined by blanks, as a format with blanks spans them), undefined if it does not match.
      type(value_object), intent(inout) :: value  !< Column number; its time.
      type(value_object), intent(in)    :: format !< Time format.
      logical,            intent(inout) :: ok     !< Defined.
      integer(I4P),       intent(inout) :: err    !< Type error.
      integer(I8P)                      :: c      !< Column.
      real(R8P)                         :: t      !< Time.

      c = -1_I8P
      if (.not. format%is_string) then
         ok = .false.
         err = E_NOTSTRING
         return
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
      !< `columnhead(value)`: the text of column `value` in the first row of the dataset, undefined if none.
      type(value_object), intent(inout) :: value !< Column number; its header text.
      logical,            intent(inout) :: ok    !< Defined.
      integer(I4P),       intent(inout) :: err   !< Type error.
      integer(I8P)                      :: c     !< Column.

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
   endsubroutine run

   pure function first_column(self) result(c)
   !< First data column (from 1) the expression reads, 0 if none (an unresolved name is none): the column whose header
   !< titles the item, as gnuplot `title columnhead`.
   class(expression_object), intent(in) :: self !< Expression.
   integer(I4P)                         :: c    !< Column.
   integer(I4P)                         :: k    !< Instruction counter.

   c = 0_I4P
   do k = 1_I4P, size(self%code, kind=I4P)
      if (self%code(k)%op == OP_COLUMN .and. self%code(k)%arg >= 1_I4P) then
         c = self%code(k)%arg
         return
      endif
   enddo
   endfunction first_column

   pure function plain_column(self) result(c)
   !< The data column (from 1) of a plain column field (`using 2`, `using "name"` once resolved), 0 for any other
   !< expression (`$2`, `($2*2)`, column 0): gnuplot skips a point whose plain column holds no number, and leaves an
   !< expression on it undefined.
   class(expression_object), intent(in) :: self !< Expression.
   integer(I4P)                         :: c    !< Column.

   c = 0_I4P
   if (.not. allocated(self%code)) return
   ! a time field reads text
   if (allocated(self%timefmt)) return
   ! a compiled expression keeps its source text, a plain column (set_column, set_name) has none
   if (allocated(self%text)) then
      if (len(self%text) > 0) return
   endif
   if (size(self%code) /= 1) return
   if (self%code(1)%op == OP_COLUMN .and. self%code(1)%arg >= 1_I4P) c = self%code(1)%arg
   endfunction plain_column

   pure function reads_column(self, c) result(reads)
   !< Whether the expression reads the data column `c` (from 1): as a plain column or `$c`. A column read through
   !< `column(expr)` is known only when evaluated: a missing cell there reads as undefined (gnuplot reads the column
   !< the expression asks for, histograms.dem's `column(i)` with `set datafile missing`).
   class(expression_object), intent(in) :: self  !< Expression.
   integer(I4P),             intent(in) :: c     !< Column.
   logical                              :: reads !< Column read.
   integer(I4P)                         :: k     !< Instruction counter.

   reads = .false.
   if (.not. allocated(self%code)) return
   do k = 1_I4P, size(self%code, kind=I4P)
      if (self%code(k)%op == OP_COLUMN .and. self%code(k)%arg == c) then
         reads = .true.
         return
      endif
   enddo
   endfunction reads_column

   elemental function name_count(self) result(n)
   !< Number of column header names used.
   class(expression_object), intent(in) :: self !< Expression.
   integer(I4P)                         :: n    !< Names.

   n = 0_I4P
   if (allocated(self%names)) n = size(self%names, kind=I4P)
   endfunction name_count

   pure function name_of(self, k) result(name)
   !< The `k`-th column header name.
   class(expression_object), intent(in) :: self !< Expression.
   integer(I4P),             intent(in) :: k    !< Name index.
   character(len=:), allocatable        :: name !< Name.

   name = self%names(k)%text
   endfunction name_of

   pure function resolve(self, header) result(resolved)
   !< The expression with its column header names replaced by their column numbers in `header` (the names of columns
   !< 1, 2, ...; trailing blanks ignored); a name not in it reads no column: undefined.
   class(expression_object), intent(in) :: self      !< Expression.
   character(len=*),         intent(in) :: header(:) !< Column names.
   type(expression_object)              :: resolved  !< Resolved expression.
   integer(I4P)                         :: k         !< Instruction counter.
   integer(I4P)                         :: c         !< Column counter.

   resolved = self
   do k = 1_I4P, size(resolved%code, kind=I4P)
      if (resolved%code(k)%op /= OP_COLUMN_NAMED) cycle
      associate(name => self%names(resolved%code(k)%arg)%text)
         resolved%code(k) = instruction_object(op=OP_COLUMN, arg=NO_COLUMN)
         do c = 1_I4P, size(header, kind=I4P)
            if (trim(header(c)) == name) then
               resolved%code(k)%arg = c
               exit
            endif
         enddo
      endassociate
   enddo
   endfunction resolve

   pure subroutine set_column(self, c)
   !< Make the expression the plain column `c` (0 is the point number).
   class(expression_object), intent(inout) :: self !< Expression.
   integer(I4P),             intent(in)    :: c    !< Column.

   self%text = ''
   call single_instruction(self, OP_COLUMN, c)
   if (allocated(self%names)) deallocate(self%names)
   allocate(self%names(0))
   self%depth = 1_I4P
   endsubroutine set_column

   pure subroutine set_name(self, name)
   !< Make the expression the plain column of header `name`, as gnuplot `using 1:"name"`.
   class(expression_object), intent(inout) :: self !< Expression.
   character(len=*),         intent(in)    :: name !< Column header name.

   self%text = ''
   call single_instruction(self, OP_COLUMN_NAMED, 1_I4P)
   self%names = [name_object(name)]
   self%depth = 1_I4P
   endsubroutine set_name

   pure subroutine single_instruction(self, op, arg)
   !< Make the code the one instruction `op arg` (by components: nvfortran 26.9 crashes copying an array constructor
   !< of a structure constructor whose components hold a deferred-length character, `[instruction_object(...)]`).
   class(expression_object), intent(inout) :: self        !< Expression.
   integer(I4P),             intent(in)    :: op          !< Operation code.
   integer(I4P),             intent(in)    :: arg         !< Argument.
   type(instruction_object)                :: instruction !< The instruction.

   instruction%op = op
   instruction%arg = arg
   if (allocated(self%code)) deallocate(self%code)
   allocate(self%code(1))
   self%code(1) = instruction
   endsubroutine single_instruction

   recursive function value_at(self, x, real_part, host) result(v)
   !< Value of an expression compiled with a dummy variable at the variable value `x`; NaN if undefined (a complex
   !< value too, unless `real_part`: its real part).
   class(expression_object), intent(in)           :: self      !< Expression.
   real(R8P),                intent(in)           :: x         !< Variable value.
   logical,                  intent(in), optional :: real_part !< A complex value's real part.
   class(expression_host),   intent(inout), optional :: host   !< Interpreter (see `expression_host`).
   real(R8P)                                      :: v         !< Value.

   v = self%evaluate([x], 0_I4P, real_part=present_true(real_part), host=host)
   endfunction value_at

   pure function present_true(flag) result(yes)
   !< Whether the optional `flag` is present and true.
   logical, intent(in), optional :: flag !< Flag.
   logical                       :: yes  !< Present and true.

   yes = .false.
   if (present(flag)) yes = flag
   endfunction present_true

   ! private procedures
   pure subroutine push_instruction(list, item)
   !< Append `item` to `list` (an unallocated `list` is empty), through a temporary: see `push`.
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

   pure subroutine push_array(list, item)
   !< Append `item` to `list` (an unallocated `list` is empty), through a temporary: see `push`.
   type(user_array), allocatable, intent(inout) :: list(:)  !< List.
   type(user_array),              intent(in)    :: item     !< New item.
   type(user_array), allocatable                :: grown(:) !< List, one more.
   integer(I4P)                                 :: n        !< Items before the push.

   n = 0_I4P
   if (allocated(list)) n = size(list, kind=I4P)
   allocate(grown(n + 1_I4P))
   if (n > 0_I4P) grown(1_I4P:n) = list
   grown(n + 1_I4P) = item
   call move_alloc(grown, list)
   endsubroutine push_array

   pure subroutine push_variable(list, item)
   !< Append `item` to `list` (an unallocated `list` is empty), through a temporary: see `push`.
   type(user_variable), allocatable, intent(inout) :: list(:)  !< List.
   type(user_variable),              intent(in)    :: item     !< New item.
   type(user_variable), allocatable                :: grown(:) !< List, one more.
   integer(I4P)                                    :: n        !< Items before the push.

   n = 0_I4P
   if (allocated(list)) n = size(list, kind=I4P)
   allocate(grown(n + 1_I4P))
   if (n > 0_I4P) grown(1_I4P:n) = list
   grown(n + 1_I4P) = item
   call move_alloc(grown, list)
   endsubroutine push_variable

   pure subroutine push_function(list, item)
   !< Append `item` to `list` (an unallocated `list` is empty), through a temporary: see `push`.
   type(user_function), allocatable, intent(inout) :: list(:)  !< List.
   type(user_function),              intent(in)    :: item     !< New item.
   type(user_function), allocatable                :: grown(:) !< List, one more.
   integer(I4P)                                    :: n        !< Items before the push.

   n = 0_I4P
   if (allocated(list)) n = size(list, kind=I4P)
   allocate(grown(n + 1_I4P))
   if (n > 0_I4P) grown(1_I4P:n) = list
   grown(n + 1_I4P) = item
   call move_alloc(grown, list)
   endsubroutine push_function

   pure subroutine push_expression(list, item)
   !< Append `item` to `list` (an unallocated `list` is empty), through a temporary: see `push`.
   type(expression_object), allocatable, intent(inout) :: list(:)  !< List.
   type(expression_object),              intent(in)    :: item     !< New item.
   type(expression_object), allocatable                :: grown(:) !< List, one more.
   integer(I4P)                                        :: n        !< Items before the push.

   n = 0_I4P
   if (allocated(list)) n = size(list, kind=I4P)
   allocate(grown(n + 1_I4P))
   if (n > 0_I4P) grown(1_I4P:n) = list
   grown(n + 1_I4P) = item
   call move_alloc(grown, list)
   endsubroutine push_expression
endmodule foresight_expression
