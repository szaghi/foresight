!< foresight_expression_ops, value type, expression_host, opcodes and math/string/sprintf ops.
module foresight_expression_ops
!< foresight_expression_ops, value type, expression_host, opcodes and math/string/sprintf ops.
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


implicit none
private
public :: value_object
public :: instruction_object
public :: name_object
public :: value_list
public :: expression_host
public :: push
public :: push_name
public :: LEVELS
public :: FUNCTIONS
public :: STRING_FUNCTIONS
public :: LEAST_ARGS
public :: MOST_ARGS
public :: ROW_FUNCTIONS
public :: OP_CONSTANT
public :: OP_COLUMN
public :: OP_COLUMN_OF
public :: OP_NEGATE
public :: OP_NOT
public :: OP_TRUTH
public :: OP_ADD
public :: OP_SUBTRACT
public :: OP_MULTIPLY
public :: OP_DIVIDE
public :: OP_MODULO
public :: OP_POWER
public :: OP_ATAN2
public :: OP_LT
public :: OP_LE
public :: OP_GT
public :: OP_GE
public :: OP_EQ
public :: OP_NE
public :: OP_FUNCTION
public :: OP_JUMP
public :: OP_JUMP_UNLESS
public :: OP_AND_JUMP
public :: OP_OR_JUMP
public :: OP_COLUMN_NAMED
public :: OP_LOAD
public :: SUM_FRAME
public :: OP_COLLAPSE
public :: OP_CONCAT
public :: OP_STREQ
public :: OP_STRNE
public :: OP_SUBSTRING
public :: OP_CALL
public :: OP_STRCOL
public :: OP_COLUMNHEAD
public :: OP_TIMECOLUMN
public :: OP_ELEMENT
public :: OP_RECURSE
public :: OP_RETURN
public :: OP_STOP
public :: OP_DEPTH
public :: OP_BAND
public :: OP_BOR
public :: OP_BXOR
public :: OP_SHL
public :: OP_SHR
public :: OP_BNOT
public :: OP_BLOCK
public :: OP_RAND
public :: OP_SPECIAL
public :: OP_ASSIGN
public :: OP_FETCH
public :: OP_ASSIGN_ELEMENT
public :: OP_VOXEL
public :: OP_FETCH_ELEMENT
public :: NO_COLUMN
public :: DEFAULT_TIMEFMT
public :: E_NONE
public :: E_NONNUMERIC
public :: E_NOTSTRING
public :: E_BOOLEAN
public :: E_FORMAT
public :: E_STRING_ARG
public :: E_NUMBER_ARG
public :: E_INDEX
public :: E_UNSET
public :: E_DEPTH
public :: E_BITWISE
public :: E_BLOCK
public :: E_UNDEF
public :: E_UNINIT
public :: E_SEED
public :: E_ORDER
public :: E_NOVAR
public :: E_NOVOXEL
public :: E_BRANCH
public :: E_INTEGER_Z
public :: MAX_NESTING
public :: MAX_CALLS
public :: MOST
public :: LEAST
public :: OVERFLOW_IGNORE
public :: OVERFLOW_FLOAT
public :: OVERFLOW_UNDEFINED
public :: OVERFLOW_NAN
public :: HUGE_REAL
public :: LOG_HUGE
public :: LOG_TINY
public :: INT_LIMIT
public :: INT_GUARANTEED
public :: EXACT_HALF
public :: PI
public :: ZERO_IMAG
public :: check_name
public :: in_level
public :: binary_code
public :: real_of
public :: truth
public :: logical_value
public :: int_value
public :: binary
public :: integer_binary
public :: fits_product
public :: unary_degrees
public :: unary
public :: magnitude
public :: angle
public :: complex_value
public :: complex_binary
public :: complex_unary
public :: inverse_trig
public :: safe_add
public :: divisible
public :: safe_power
public :: closing
public :: top_comma
public :: split_list
public :: string_value
public :: number_text
public :: undefined_value
public :: random_next
public :: operands
public :: bitwise
public :: error_text
public :: special
public :: numeric
public :: condition
public :: string_binary
public :: substring
public :: whole
public :: string_function
public :: sprintf_value
public :: count_words
public :: nth_word
public :: trim_blanks
public :: is_blank
public :: to_lower
public :: index_of
public :: list_text
public :: slice_list
public :: lines_list
public :: any_name

interface push
   module procedure push_name
   module procedure push_list
   module procedure push_value
endinterface push

! operation codes
integer(I4P), parameter :: OP_CONSTANT    = 1_I4P  !< Push the constant.
integer(I4P), parameter :: OP_COLUMN      = 2_I4P  !< Push column `arg`.
integer(I4P), parameter :: OP_COLUMN_OF   = 3_I4P  !< Replace the top with the column it numbers.
integer(I4P), parameter :: OP_NEGATE      = 4_I4P  !< Unary minus.
integer(I4P), parameter :: OP_NOT         = 5_I4P  !< Logical not.
integer(I4P), parameter :: OP_TRUTH       = 6_I4P  !< Replace the top with 0 or 1.
integer(I4P), parameter :: OP_ADD         = 7_I4P  !< `+`; binary operators run from here to OP_NE.
integer(I4P), parameter :: OP_SUBTRACT    = 8_I4P  !< `-`.
integer(I4P), parameter :: OP_MULTIPLY    = 9_I4P  !< `*`.
integer(I4P), parameter :: OP_DIVIDE      = 10_I4P !< `/`.
integer(I4P), parameter :: OP_MODULO      = 11_I4P !< `%`.
integer(I4P), parameter :: OP_POWER       = 12_I4P !< `**`.
integer(I4P), parameter :: OP_ATAN2       = 13_I4P !< `atan2(y, x)`.
integer(I4P), parameter :: OP_LT          = 14_I4P !< `<`.
integer(I4P), parameter :: OP_LE          = 15_I4P !< `<=`.
integer(I4P), parameter :: OP_GT          = 16_I4P !< `>`.
integer(I4P), parameter :: OP_GE          = 17_I4P !< `>=`.
integer(I4P), parameter :: OP_EQ          = 18_I4P !< `==`.
integer(I4P), parameter :: OP_NE          = 19_I4P !< `!=`.
integer(I4P), parameter :: OP_FUNCTION    = 20_I4P !< Function `arg` of the top.
integer(I4P), parameter :: OP_JUMP        = 21_I4P !< Jump to `arg`.
integer(I4P), parameter :: OP_JUMP_UNLESS = 22_I4P !< Pop; jump to `arg` if false.
integer(I4P), parameter :: OP_AND_JUMP    = 23_I4P !< If the top is false: make it 0, jump to `arg`; else pop.
integer(I4P), parameter :: OP_OR_JUMP     = 24_I4P !< If the top is true: make it 1, jump to `arg`; else pop.
integer(I4P), parameter :: OP_COLUMN_NAMED = 25_I4P !< Push the column of header `names(arg)`: undefined until resolved.
integer(I4P), parameter :: OP_LOAD         = 26_I4P !< Push a copy of stack slot `arg` (a user function argument).
character(len=*), parameter :: SUM_FRAME = '(sum)' !< Frame name of a `sum` variable (no function is named so).
integer(I4P), parameter :: OP_COLLAPSE     = 27_I4P !< Drop the `arg` values under the top (a call's arguments).
integer(I4P), parameter :: OP_CONCAT       = 28_I4P !< `.`: string join.
integer(I4P), parameter :: OP_STREQ        = 29_I4P !< `eq`.
integer(I4P), parameter :: OP_STRNE        = 30_I4P !< `ne`.
integer(I4P), parameter :: OP_SUBSTRING    = 31_I4P !< `s[i:j]`: the string and both ends on the stack.
integer(I4P), parameter :: OP_CALL         = 32_I4P !< String function `arg` of the top `v%i` values.
integer(I4P), parameter :: OP_STRCOL       = 33_I4P !< Replace the top with the text of the column it numbers or names.
integer(I4P), parameter :: OP_COLUMNHEAD   = 34_I4P !< Replace the top with the header text of the column it numbers.
integer(I4P), parameter :: OP_TIMECOLUMN   = 35_I4P !< Column (under the top) read as a time with the format (top).
integer(I4P), parameter :: OP_ELEMENT      = 36_I4P !< Replace the top (an index) with that element of `lists(arg)`.
integer(I4P), parameter :: OP_RECURSE      = 37_I4P !< Call the body at `arg` on its `v%i` arguments (a recursion).
integer(I4P), parameter :: OP_RETURN       = 38_I4P !< End of a called body: its value replaces its arguments.
integer(I4P), parameter :: OP_STOP         = 39_I4P !< End of the main code, before the called bodies.
integer(I4P), parameter :: OP_DEPTH        = 40_I4P !< A call inlined in a called body: check the nested calls.
integer(I4P), parameter :: OP_BAND         = 41_I4P !< `&`; the bitwise operators of integers run from here to OP_SHR.
integer(I4P), parameter :: OP_BOR          = 42_I4P !< `|`.
integer(I4P), parameter :: OP_BXOR         = 43_I4P !< `^`.
integer(I4P), parameter :: OP_SHL          = 44_I4P !< `<<`.
integer(I4P), parameter :: OP_SHR          = 45_I4P !< `>>`, logical (gnuplot's on x86).
integer(I4P), parameter :: OP_BNOT         = 46_I4P !< `~`, unary.
integer(I4P), parameter :: OP_BLOCK        = 47_I4P !< Call the function block `blocks(arg)` on its `v%i` arguments.
integer(I4P), parameter :: OP_RAND         = 48_I4P !< gnuplot's rand(x) of the top: the next pseudo-random number.
integer(I4P), parameter :: OP_SPECIAL      = 49_I4P !< A special function `MATH_FUNCTIONS(arg)` (foresight_mathlib) of
                                                    !< its `MATH_ARGS(arg)` arguments.
integer(I4P), parameter :: OP_ASSIGN       = 50_I4P !< `name = value` inside an expression: the top stored in the user
                                                    !< variable `stores(arg)` (the host's `host_store`), and kept.
integer(I4P), parameter :: OP_FETCH        = 51_I4P !< Push the user variable `stores(arg)` as it is now (`host_fetch`),
                                                    !< `v` its value when compiled if none (`calls` 1 when it had one).
integer(I4P), parameter :: OP_ASSIGN_ELEMENT = 52_I4P !< `name[i] = value` inside an expression: the top stored in
                                                      !< element i (below it) of the array `stores(arg)`
                                                      !< (`host_element_store`); the index dropped, the value kept.
integer(I4P), parameter :: OP_VOXEL         = 54_I4P !< `voxel(x, y, z)`: the three tops replaced by the active voxel
                                                    !< grid's value there (`host_voxel`), gnuplot 6.0's.
integer(I4P), parameter :: OP_FETCH_ELEMENT = 53_I4P !< Replace the top (an index) with that element of the array
                                                     !< `stores(arg)` as it is now (`host_element_fetch`).

! functions of the data row: `strcol(N)` and `stringcolumn(N)` the text of a column, `columnhead(N)` and
! `columnheader(N)` the header text of a column (OP_STRCOL, OP_COLUMNHEAD)
character(len=*), parameter :: ROW_FUNCTIONS(5) = [character(len=12) :: 'strcol', 'stringcolumn', 'columnhead', &
                                                   'columnheader', 'timecolumn']

integer(I4P), parameter :: NO_COLUMN = -huge(1_I4P) !< Column of a header name found nowhere: reads nothing.
character(len=*), parameter :: DEFAULT_TIMEFMT = '%d/%m/%y,%H:%M' !< gnuplot's default `set timefmt`.

! one-argument functions, the `OP_FUNCTION` argument is the index
character(len=*), parameter :: FUNCTIONS(22) = [character(len=5) :: 'abs', 'acos', 'asin', 'atan', 'ceil', 'cos', &
                                                'cosh', 'exp', 'floor', 'int', 'log', 'log10', 'sgn', 'sin', 'sinh', &
                                                'sqrt', 'tan', 'tanh', 'real', 'imag', 'arg', 'conj']

! functions of strings, the `OP_CALL` argument is the index; their least and most arguments
character(len=*), parameter :: STRING_FUNCTIONS(11) = [character(len=8) :: 'sprintf', 'gprintf', 'strlen', 'substr', &
                                                       'strstrt', 'words', 'word', 'trim', 'strftime', 'strptime', &
                                                       'rgbcolor']
integer(I4P),     parameter :: LEAST_ARGS(11) = [1_I4P, 2_I4P, 1_I4P, 3_I4P, 2_I4P, 1_I4P, 2_I4P, 1_I4P, 2_I4P, 2_I4P, &
                                                 1_I4P]
integer(I4P),     parameter :: MOST_ARGS(11)  = [huge(1_I4P), 2_I4P, 1_I4P, 3_I4P, 2_I4P, 1_I4P, 2_I4P, 1_I4P, 2_I4P, &
                                                 2_I4P, 1_I4P]

! errors of typed values (a constant expression reports them, a data row is undefined)
integer(I4P), parameter :: E_NONE       = 0_I4P !< No error.
integer(I4P), parameter :: E_NONNUMERIC = 1_I4P !< A string without a leading number in arithmetic.
integer(I4P), parameter :: E_NOTSTRING  = 2_I4P !< A number given to a string operator or function.
integer(I4P), parameter :: E_BOOLEAN    = 3_I4P !< A string as a condition.
integer(I4P), parameter :: E_FORMAT     = 4_I4P !< A bad sprintf/gprintf format.
integer(I4P), parameter :: E_STRING_ARG = 5_I4P !< A string printed with a numeric conversion.
integer(I4P), parameter :: E_NUMBER_ARG = 6_I4P !< A number printed with `%s`.
integer(I4P), parameter :: E_INDEX      = 7_I4P !< An array index out of range.
integer(I4P), parameter :: E_UNSET      = 8_I4P !< An array element never set.
integer(I4P), parameter :: E_DEPTH      = 9_I4P !< Too many nested calls of recursive user functions.
integer(I4P), parameter :: E_BITWISE    = 10_I4P !< A real or a string given to a bitwise operator.
integer(I4P), parameter :: E_BLOCK      = 11_I4P !< A function block failed: its message in the host's `block_message`.
integer(I4P), parameter :: E_UNDEF      = 12_I4P !< The value is gnuplot's undefined one (`print` shows `<undefined>`).
integer(I4P), parameter :: E_UNINIT     = 13_I4P !< An operation on gnuplot's undefined value.
integer(I4P), parameter :: E_SEED       = 14_I4P !< rand(x): x not an integer seed.
integer(I4P), parameter :: E_ORDER      = 15_I4P !< A real order of besjn, besyn, besin or expint (`order_message`).
integer(I4P), parameter :: E_NOVAR      = 16_I4P !< A variable assigned by an expression read before it has a value.
integer(I4P), parameter :: E_NOVOXEL    = 17_I4P !< voxel() without an active voxel grid.
integer(I4P), parameter :: E_BRANCH     = 18_I4P !< LambertW(z, k) with a real k.
integer(I4P), parameter :: E_INTEGER_Z  = 19_I4P !< LambertW or lnGamma of an integer (gnuplot's complex only).

! binary operator levels of the grammar, loosest first
character(len=*), parameter :: LEVELS(10) = [character(len=11) :: '||', '&&', '|', '^', '&', '== != eq ne', &
                                                 '< <= > >=', '<< >>', '+ - .', '* / %'] !< C's, as gnuplot.

integer(I4P), parameter :: MAX_NESTING = 256_I4P                     !< Deepest parentheses and unary chains.
integer(I4P), parameter :: MAX_CALLS   = 251_I4P                     !< Most nested user function calls (gnuplot's).
integer(I8P), parameter :: MOST        = huge(1_I8P)                 !< Largest integer.
integer(I8P), parameter :: LEAST       = -MOST - 1_I8P               !< Smallest integer.
integer(I4P), parameter :: OVERFLOW_IGNORE    = 0_I4P !< `unset overflow`: `+` and `-` wrap, `*` and `**` give a real.
integer(I4P), parameter :: OVERFLOW_FLOAT     = 1_I4P !< `set overflow [float]`: a real (gnuplot's default).
integer(I4P), parameter :: OVERFLOW_UNDEFINED = 2_I4P !< `set overflow undefined`: the value is undefined.
integer(I4P), parameter :: OVERFLOW_NAN       = 3_I4P !< `set overflow NaN`: NaN.
real(R8P),    parameter :: HUGE_REAL   = huge(1.0_R8P)               !< Largest real.
real(R8P),    parameter :: LOG_HUGE    = log(HUGE_REAL) - 1.0e-6_R8P !< Largest safe `exp` argument.
real(R8P),    parameter :: LOG_TINY    = -745.0_R8P                  !< `exp` of less is 0.
real(R8P),    parameter :: INT_LIMIT   = 2.0_R8P**63                 !< Reals from here on are not I8P integers.
real(R8P),    parameter :: INT_GUARANTEED = 9.22337203685477478e+18_R8P !< gnuplot's LARGEST_GUARANTEED_NONOVERFLOW: int().
real(R8P),    parameter :: EXACT_HALF  = 2.0_R8P**52                 !< gnuplot's LARGEST_EXACT_INT/2: floor(), ceil().
real(R8P),    parameter :: PI          = acos(-1.0_R8P)              !< pi.
real(R8P),    parameter :: ZERO_IMAG   = 1.0e-8_R8P                  !< gnuplot's `set zero`: a larger imaginary part
                                                                     !< makes a plotted value undefined.

type :: value_object
   !< Stack value: an integer, a real or a string, as in gnuplot.
   real(R8P)                     :: r         = 0.0_R8P !< Real value.
   integer(I8P)                  :: i         = 0_I8P   !< Integer value.
   logical                       :: is_int    = .false. !< Integer.
   logical                       :: is_string = .false. !< String, in `s`.
   ! before `s`: nvfortran 26.9 fort1 crashes on a component after the deferred-length one here
   logical                       :: is_undef = .false.  !< gnuplot's undefined value: an array element without one, a
                                                        !< function block's missing return.
   real(R8P)                     :: im        = 0.0_R8P !< Imaginary part of a complex value, gnuplot's {re, im}.
   character(len=:), allocatable :: s                   !< String value.
endtype value_object

type :: name_object
   !< Column header name.
   character(len=:), allocatable :: text !< Name.
endtype name_object

type :: value_list
   !< The elements of an array (gnuplot `array A[N]`) or the lines of a datablock, indexed at run time.
   type(value_object), allocatable :: items(:) !< Elements.
   logical,            allocatable :: set(:)   !< The element has a value (an array element may have none).
endtype value_list

type :: instruction_object
   !< Stack code instruction.
   integer(I4P)       :: op    = OP_CONSTANT !< Operation code.
   integer(I4P)       :: arg   = 0_I4P       !< Column, function or jump target.
   type(value_object) :: v                   !< Constant.
   integer(I4P)       :: calls = 0_I4P       !< OP_RECURSE: nested calls added.
endtype instruction_object

type, abstract :: expression_host
   !< What runs the function blocks an expression calls and keeps the variables it assigns and reads as it runs: a
   !< script interpreter (foresight_script's `script_object`), passed to `evaluate`, `value_at`, ... and to the
   !< symbols' `constant`, `assign`, ... Absent, a function block is an error, an assignment inside an expression stores
   !< nothing and a variable keeps the value it had when compiled: no module state, so independent interpreters may
   !< run at once.
   character(len=:), allocatable :: block_message !< Message of the last function block failure.
   integer(I8P) :: rand_seeds(2) = 1234567890_I8P !< gnuplot's rand seeds (L'Ecuyer's combined generator).
   integer(I4P) :: overflow_mode = OVERFLOW_FLOAT !< Integer overflow of `+ - * **` (gnuplot `set|unset overflow`).
   contains
      procedure(host_block_interface),         deferred, pass(host) :: host_block         !< Run a function block.
      procedure(host_store_interface),         deferred, pass(host) :: host_store         !< Store a user variable.
      procedure(host_fetch_interface),         deferred, pass(host) :: host_fetch         !< A user variable now.
      procedure(host_element_store_interface), deferred, pass(host) :: host_element_store !< Store an array element.
      procedure(host_element_fetch_interface), deferred, pass(host) :: host_element_fetch !< An array element now.
      procedure(host_voxel_interface),         deferred, pass(host) :: host_voxel         !< The active voxel grid.
      procedure(host_palette_interface),       deferred, pass(host) :: host_palette       !< gnuplot's palette(z).
endtype expression_host

abstract interface
   recursive subroutine host_block_interface(host, name, args, result, ok, message)
   !< Run the function block `name` on `args` (gnuplot's ARGC, ARGV): its returned value; `ok` false if it failed
   !< (`message`, empty when it returned no value).
   import :: expression_host, value_object
   class(expression_host),        intent(inout) :: host    !< Interpreter.
   character(len=*),              intent(in)    :: name    !< Block name.
   type(value_object),            intent(in)    :: args(:) !< Arguments.
   type(value_object),            intent(out)   :: result  !< Returned value.
   logical,                       intent(out)   :: ok      !< A value returned.
   character(len=:), allocatable, intent(out)   :: message !< Error, empty if none.
   endsubroutine host_block_interface

   subroutine host_store_interface(host, name, v)
   !< Set the user variable `name` to `v` (an assignment inside an expression, gnuplot's `(a = 2, a + 1)`).
   import :: expression_host, value_object
   class(expression_host), intent(inout) :: host !< Interpreter.
   character(len=*),       intent(in)    :: name !< Variable name.
   type(value_object),     intent(in)    :: v    !< Value.
   endsubroutine host_store_interface

   subroutine host_fetch_interface(host, name, v, found)
   !< Value of the user variable `name` now, `found` false if none.
   import :: expression_host, value_object
   class(expression_host), intent(inout) :: host  !< Interpreter.
   character(len=*),       intent(in)    :: name  !< Variable name.
   type(value_object),     intent(out)   :: v     !< Value.
   logical,                intent(out)   :: found !< A variable of that name.
   endsubroutine host_fetch_interface

   subroutine host_element_store_interface(host, name, i, v, ok)
   !< Set element `i` of the user array `name` to `v` (`(A[i] = $2)` inside an expression), `ok` false if `i` is out
   !< of range.
   import :: expression_host, I8P, value_object
   class(expression_host), intent(inout) :: host !< Interpreter.
   character(len=*),       intent(in)    :: name !< Array name.
   integer(I8P),           intent(in)    :: i    !< Element.
   type(value_object),     intent(in)    :: v    !< Value.
   logical,                intent(out)   :: ok   !< Stored.
   endsubroutine host_element_store_interface

   subroutine host_element_fetch_interface(host, name, i, v, found, set)
   !< Element `i` of the user array `name` now, `found` false if no such array or `i` is out of range, `set` false if
   !< it has no value.
   import :: expression_host, I8P, value_object
   class(expression_host), intent(inout) :: host  !< Interpreter.
   character(len=*),       intent(in)    :: name  !< Array name.
   integer(I8P),           intent(in)    :: i     !< Element.
   type(value_object),     intent(out)   :: v     !< Value.
   logical,                intent(out)   :: found !< In range.
   logical,                intent(out)   :: set   !< With a value.
   endsubroutine host_element_fetch_interface

   subroutine host_voxel_interface(host, p, v, found)
   !< The active voxel grid's value at `p` (NaN out of its ranges), `found` false if no grid is active.
   import :: expression_host, R8P
   class(expression_host), intent(inout) :: host  !< Interpreter.
   real(R8P),              intent(in)    :: p(3)  !< Point.
   real(R8P),              intent(out)   :: v     !< Value.
   logical,                intent(out)   :: found !< A grid is active.
   endsubroutine host_voxel_interface

   subroutine host_palette_interface(host, z, v)
   !< gnuplot 6.0's palette(z): the packed 24-bit color of `z` in the current palette over the current color axis.
   import :: expression_host, R8P
   class(expression_host), intent(inout) :: host !< Interpreter.
   real(R8P),              intent(in)    :: z    !< Value.
   real(R8P),              intent(out)   :: v    !< Packed color.
   endsubroutine host_palette_interface
endinterface



contains
   pure subroutine check_name(name, iostat, iomsg)
   !< A user symbol name: a letter or `_`, then letters, digits, `_`.
   character(len=*),              intent(in)  :: name   !< Name.
   integer(I4P),                  intent(out) :: iostat !< 0 if valid.
   character(len=:), allocatable, intent(out) :: iomsg  !< Error message.
   character(len=*), parameter :: LETTERS = UNAME_START

   iostat = 0_I4P
   iomsg = ''
   if (len(name) == 0) then
      iostat = 1_I4P
   elseif (scan(name(1:1), LETTERS) == 0 .or. verify(name, UNAME_CHARS) > 0) then
      iostat = 1_I4P
   endif
   if (iostat /= 0_I4P) iomsg = 'invalid name "'//name//'"'
   endsubroutine check_name

   pure function in_level(operator, level) result(yes)
   !< Whether `operator` is a binary operator of grammar level `level`.
   character(len=*), intent(in) :: operator !< Operator.
   integer(I4P),     intent(in) :: level    !< Level in `LEVELS`.
   logical                      :: yes      !< Operator of the level.

   yes = index(' '//trim(LEVELS(level))//' ', ' '//operator//' ') > 0
   endfunction in_level

   pure function binary_code(operator) result(op)
   !< Operation code of a binary operator.
   character(len=*), intent(in) :: operator !< Operator.
   integer(I4P)                 :: op       !< Operation code.

   select case (operator)
   case ('+')
      op = OP_ADD
   case ('-')
      op = OP_SUBTRACT
   case ('*')
      op = OP_MULTIPLY
   case ('/')
      op = OP_DIVIDE
   case ('%')
      op = OP_MODULO
   case ('<')
      op = OP_LT
   case ('<=')
      op = OP_LE
   case ('>')
      op = OP_GT
   case ('>=')
      op = OP_GE
   case ('==')
      op = OP_EQ
   case ('.')
      op = OP_CONCAT
   case ('eq')
      op = OP_STREQ
   case ('ne')
      op = OP_STRNE
   case ('&')
      op = OP_BAND
   case ('|')
      op = OP_BOR
   case ('^')
      op = OP_BXOR
   case ('<<')
      op = OP_SHL
   case ('>>')
      op = OP_SHR
   case default
      op = OP_NE
   endselect
   endfunction binary_code

   pure function real_of(a) result(r)
   !< Real value of `a`.
   type(value_object), intent(in) :: a !< Value.
   real(R8P)                      :: r !< Real value.

   if (a%is_int) then
      r = real(a%i, R8P)
   else
      r = a%r
   endif
   endfunction real_of

   pure function truth(a) result(yes)
   !< Whether `a` is not zero.
   type(value_object), intent(in) :: a   !< Value.
   logical                        :: yes !< Not zero.

   if (a%is_int) then
      yes = a%i /= 0_I8P
   else
      yes = a%r /= 0.0_R8P
   endif
   endfunction truth

   pure function logical_value(yes) result(a)
   !< Integer 1 or 0.
   logical, intent(in) :: yes !< Truth.
   type(value_object)  :: a   !< Value.

   a = value_object(is_int=.true.)
   if (yes) a%i = 1_I8P
   endfunction logical_value

   pure function int_value(i) result(a)
   !< Integer value.
   integer(I8P), intent(in) :: i !< Integer.
   type(value_object)       :: a !< Value.

   a = value_object(i=i, is_int=.true.)
   endfunction int_value

   pure subroutine binary(op, a, b, c, ok, mode)
   !< c = a op b: an integer when both are and the result fits, else a real; `ok` false if undefined. An integer
   !< overflow follows `mode` (gnuplot `set overflow`; OVERFLOW_FLOAT when absent).
   integer(I4P),       intent(in)    :: op   !< Operation code.
   type(value_object), intent(in)    :: a    !< Left operand.
   type(value_object), intent(in)    :: b    !< Right operand.
   type(value_object), intent(out)   :: c    !< Result.
   logical,            intent(inout) :: ok   !< Defined.
   integer(I4P),       intent(in), optional :: mode !< Integer overflow handling.
   real(R8P)                         :: x    !< Left operand, real.
   real(R8P)                         :: y    !< Right operand, real.
   logical                           :: done !< Integer result computed.
   integer(I4P)                      :: m    !< `mode`, or the default.

   c = value_object()
   done = .false.
   m = OVERFLOW_FLOAT
   if (present(mode)) m = mode
   if (a%is_int .and. b%is_int) call integer_binary(op, a%i, b%i, c, done, ok, m)
   if (done .or. .not. ok) return
   x = real_of(a)
   y = real_of(b)
   if (a%im /= 0.0_R8P .or. b%im /= 0.0_R8P) then
      call complex_binary(op, a, b, c, ok)
      return
   endif
   if (op == OP_POWER .and. x < 0.0_R8P .and. y /= aint(y)) then
      ! a negative base with a fractional exponent: complex, gnuplot's polar power
      call complex_binary(op, a, b, c, ok)
      return
   endif
   select case (op)
   case (OP_ADD)
      call safe_add(x, y, c%r, ok)
   case (OP_SUBTRACT)
      call safe_add(x, -y, c%r, ok)
   case (OP_MULTIPLY)
      ! Fortran does not short-circuit: the guards are nested, never joined by .and.
      if (abs(x) > 1.0_R8P) ok = abs(y) <= HUGE_REAL / abs(x)
      if (ok) c%r = x * y
   case (OP_DIVIDE)
      ok = divisible(x, y)
      if (ok) c%r = x / y
   case (OP_MODULO)
      ok = divisible(x, y)
      if (ok) c%r = mod(x, y)
   case (OP_POWER)
      call safe_power(x, y, c%r, ok)
   case (OP_ATAN2)
      if (x /= 0.0_R8P .or. y /= 0.0_R8P) c%r = atan2(x, y)
   case (OP_LT)
      c = logical_value(x < y)
   case (OP_LE)
      c = logical_value(x <= y)
   case (OP_GT)
      c = logical_value(x > y)
   case (OP_GE)
      c = logical_value(x >= y)
   case (OP_EQ)
      c = logical_value(x == y)
   case (OP_NE)
      c = logical_value(x /= y)
   endselect
   endsubroutine binary

   pure subroutine integer_binary(op, i, j, c, done, ok, mode)
   !< c = i op j on integers; `done` false when the result is not an integer (overflow, negative power, atan2); an
   !< overflow follows `mode`.
   integer(I4P),       intent(in)    :: op   !< Operation code.
   integer(I8P),       intent(in)    :: i    !< Left operand.
   integer(I8P),       intent(in)    :: j    !< Right operand.
   type(value_object), intent(inout) :: c    !< Result.
   logical,            intent(out)   :: done !< Integer result computed.
   logical,            intent(inout) :: ok   !< Defined.
   integer(I4P),       intent(in)    :: mode !< Integer overflow handling (gnuplot `set overflow`).
   integer(I8P)                      :: base !< Power base.
   integer(I8P)                      :: e    !< Remaining power exponent.
   integer(I8P)                      :: p    !< Power result.

   done = .true.
   select case (op)
   case (OP_ADD)
      ! each bound is computed only on the side where it cannot overflow itself
      if (j > 0_I8P) then
         done = i <= MOST - j
      else
         done = i >= LEAST - j
      endif
      if (done) then
         c = int_value(i + j)
      elseif (j > 0_I8P) then
         ! wrapped as two's complement: each term moved by 2**63, the sum in range
         call overflowed(c, done, ok, (i + LEAST) + (j + LEAST))
      else
         call overflowed(c, done, ok, (i - LEAST) + (j - LEAST))
      endif
   case (OP_SUBTRACT)
      if (j < 0_I8P) then
         done = i <= MOST + j
      else
         done = i >= LEAST + j
      endif
      if (done) then
         c = int_value(i - j)
      elseif (j < 0_I8P) then
         call overflowed(c, done, ok, (i + LEAST) - (j - LEAST))
      else
         call overflowed(c, done, ok, (i - LEAST) - (j + LEAST))
      endif
   case (OP_MULTIPLY)
      done = fits_product(i, j)
      if (done) then
         c = int_value(i * j)
      else
         call overflowed(c, done, ok)
      endif
   case (OP_DIVIDE, OP_MODULO)
      if (j == 0_I8P) then
         ok = .false.
      elseif (j == -1_I8P) then
         ! LEAST / -1 overflows, and traps on x86
         if (op == OP_MODULO) then
            c = int_value(0_I8P)
         else
            done = i /= LEAST
            if (done) c = int_value(-i)
         endif
      elseif (op == OP_DIVIDE) then
         c = int_value(i / j)
      else
         c = int_value(mod(i, j))
      endif
   case (OP_POWER)
      ! gnuplot: a negative exponent gives a real, 2**-1 is 0.5
      done = j >= 0_I8P
      if (.not. done) return
      p = 1_I8P
      base = i
      e = j
      do while (e > 0_I8P .and. done)
         if (mod(e, 2_I8P) == 1_I8P) then
            done = fits_product(p, base)
            if (done) p = p * base
         endif
         e = e / 2_I8P
         if (e > 0_I8P .and. done) then
            done = fits_product(base, base)
            if (done) base = base * base
         endif
      enddo
      if (done) then
         c = int_value(p)
      else
         call overflowed(c, done, ok)
      endif
   case (OP_ATAN2)
      done = .false.
   case (OP_LT)
      c = logical_value(i < j)
   case (OP_LE)
      c = logical_value(i <= j)
   case (OP_GT)
      c = logical_value(i > j)
   case (OP_GE)
      c = logical_value(i >= j)
   case (OP_EQ)
      c = logical_value(i == j)
   case (OP_NE)
      c = logical_value(i /= j)
   endselect
   contains
      pure subroutine overflowed(c, done, ok, wrapped)
      !< An integer overflow, after `mode`: `wrapped` (`+`, `-`; absent: a real, as gnuplot's `*` and `**`),
      !< a real (`done` false), NaN or undefined (`ok` false).
      type(value_object),     intent(inout) :: c       !< Result.
      logical,                intent(inout) :: done    !< Result computed.
      logical,                intent(inout) :: ok      !< Defined.
      integer(I8P), optional, intent(in)    :: wrapped !< Two's complement result.

      done = .false.
      select case (mode)
      case (OVERFLOW_IGNORE)
         if (present(wrapped)) then
            c = int_value(wrapped)
            done = .true.
         endif
      case (OVERFLOW_NAN)
         c = value_object(r=ieee_value(1.0_R8P, ieee_quiet_nan))
         done = .true.
      case (OVERFLOW_UNDEFINED)
         ok = .false.
      endselect
      endsubroutine overflowed
   endsubroutine integer_binary

   pure function fits_product(i, j) result(yes)
   !< Whether i*j fits an I8P integer.
   integer(I8P), intent(in) :: i   !< Factor.
   integer(I8P), intent(in) :: j   !< Factor.
   logical                  :: yes !< No overflow.

   if (i == 0_I8P .or. j == 0_I8P) then
      yes = .true.
   elseif (i == LEAST .or. j == LEAST) then
      yes = i == 1_I8P .or. j == 1_I8P
   else
      yes = abs(i) <= MOST / abs(j)
   endif
   endfunction fits_product

   pure subroutine unary_degrees(f, a, c, ok, mode)
   !< c = FUNCTIONS(f)(a) with the angles of the trigonometric functions in degrees; `ok` false if undefined.
   integer(I4P),       intent(in)    :: f  !< Function index.
   type(value_object), intent(in)    :: a  !< Argument.
   type(value_object), intent(out)   :: c  !< Result.
   logical,            intent(inout) :: ok !< Defined.
   integer(I4P),       intent(in)    :: mode !< Integer overflow handling.

   select case (trim(FUNCTIONS(f)))
   case ('sin', 'cos', 'tan')
      block
         type(value_object) :: radians !< The argument in radians, both parts.

         radians = value_object(r=real_of(a) * (PI / 180.0_R8P))
         radians%im = a%im * (PI / 180.0_R8P)
         call unary(f, radians, c, ok, mode)
      endblock
   case ('asin', 'acos', 'atan')
      call unary(f, a, c, ok, mode)
      if (ok) c%r = c%r * (180.0_R8P / PI)
   case default
      call unary(f, a, c, ok, mode)
   endselect
   endsubroutine unary_degrees

   pure recursive subroutine unary(f, a, c, ok, mode)
   !< c = FUNCTIONS(f)(a); `ok` false if undefined; an integer overflow follows `mode` (OVERFLOW_FLOAT when absent).
   integer(I4P),       intent(in)    :: f    !< Function index.
   type(value_object), intent(in)    :: a    !< Argument.
   type(value_object), intent(out)   :: c    !< Result.
   logical,            intent(inout) :: ok   !< Defined.
   integer(I4P),       intent(in), optional :: mode !< Integer overflow handling.
   character(len=:), allocatable     :: name !< Function name.
   real(R8P)                         :: x    !< Argument, real.

   c = value_object()
   x = real_of(a)
   name = trim(FUNCTIONS(f))
   ! an undefined argument: an undefined value, no comparison of it (a NaN compared traps in debug builds)
   if (ieee_is_nan(x) .or. ieee_is_nan(a%im)) then
      c%r = ieee_value(1.0_R8P, ieee_quiet_nan)
      return
   endif
   if (a%im /= 0.0_R8P .or. (x < 0.0_R8P .and. (name == 'sqrt' .or. name == 'log' .or. name == 'log10')) .or. &
       (abs(x) > 1.0_R8P .and. (name == 'asin' .or. name == 'acos')) .or. (x < 1.0_R8P .and. name == 'acosh')) then
      ! a complex argument, or a real one off the real domain of sqrt, log, asin, acos, acosh: gnuplot's complex result
      call complex_unary(name, a, c, ok)
      return
   endif
   select case (name)
   case ('arg')
      ! gnuplot's angle of a real
      if (x < 0.0_R8P) c%r = PI
   case ('imag')
      c%r = 0.0_R8P
   case ('conj')
      c = a
   case ('abs')
      if (a%is_int .and. a%i /= LEAST) then
         c = int_value(abs(a%i))
      else
         c%r = abs(x)
      endif
   case ('sgn')
      c = int_value(0_I8P)
      if (x > 0.0_R8P) c%i = 1_I8P
      if (x < 0.0_R8P) c%i = -1_I8P
   case ('int', 'floor', 'ceil')
      if (a%is_int) then
         c = a
      elseif (ieee_is_nan(x)) then
         ok = .false.
      elseif (abs(x) >= merge(INT_GUARANTEED, EXACT_HALF, name == 'int')) then
         ! beyond the integers gnuplot trusts the double to hold: NaN (undefined with `set overflow undefined`)
         c%r = ieee_value(1.0_R8P, ieee_quiet_nan)
         ok = .true.
         if (present(mode)) ok = mode /= OVERFLOW_UNDEFINED
      elseif (abs(x) < INT_LIMIT) then
         select case (name)
         case ('int')
            c = int_value(int(x, I8P))
         case ('floor')
            c = int_value(floor(x, I8P))
         case default
            c = int_value(ceiling(x, I8P))
         endselect
      else
         ok = .false.
      endif
   case ('sqrt')
      ok = x >= 0.0_R8P
      if (ok) c%r = sqrt(x)
   case ('exp')
      ok = x <= LOG_HUGE
      if (ok .and. x > LOG_TINY) c%r = exp(x)
   case ('log')
      ok = x > 0.0_R8P
      if (ok) c%r = log(x)
   case ('log10')
      ok = x > 0.0_R8P
      if (ok) c%r = log10(x)
   case ('asin')
      ok = abs(x) <= 1.0_R8P
      if (ok) c%r = asin(x)
   case ('acos')
      ok = abs(x) <= 1.0_R8P
      if (ok) c%r = acos(x)
   case ('sinh')
      ok = abs(x) <= LOG_HUGE
      if (ok) c%r = sinh(x)
   case ('cosh')
      ok = abs(x) <= LOG_HUGE
      if (ok) c%r = cosh(x)
   case ('sin')
      c%r = sin(x)
   case ('cos')
      c%r = cos(x)
   case ('tan')
      c%r = tan(x)
   case ('atan')
      c%r = atan(x)
   case ('tanh')
      c%r = tanh(x)
   case ('real')
      c%r = x
   endselect
   endsubroutine unary

   pure function magnitude(a) result(m)
   !< gnuplot's magnitude of a complex value, without spurious overflow.
   type(value_object), intent(in) :: a !< Value.
   real(R8P)                      :: m !< |a|.
   real(R8P)                      :: q !< Quotient of the parts.

   associate(re => abs(real_of(a)), im => abs(a%im))
      if (im == 0.0_R8P) then
         m = re
      elseif (re > im) then
         q = im / re
         m = re * sqrt(1.0_R8P + q * q)
      else
         q = re / im
         m = im * sqrt(1.0_R8P + q * q)
      endif
   endassociate
   endfunction magnitude

   pure function angle(a) result(t)
   !< gnuplot's angle of a complex value: 0 or pi for a real, atan2 else.
   type(value_object), intent(in) :: a !< Value.
   real(R8P)                      :: t !< Angle [rad].

   if (a%im == 0.0_R8P) then
      t = merge(0.0_R8P, PI, real_of(a) >= 0.0_R8P)
   else
      t = atan2(a%im, real_of(a))
   endif
   endfunction angle

   pure function complex_value(re, im) result(c)
   !< The value {re, im} (a real when `im` is 0).
   real(R8P), intent(in) :: re !< Real part.
   real(R8P), intent(in) :: im !< Imaginary part.
   type(value_object)    :: c  !< Value.

   c = value_object(r=re)
   c%im = im
   endfunction complex_value

   pure subroutine complex_binary(op, a, b, c, ok)
   !< c = a op b, one of them complex, by gnuplot's formulas (internal.c); `ok` false if undefined.
   integer(I4P),       intent(in)    :: op  !< Operation code.
   type(value_object), intent(in)    :: a   !< Left operand.
   type(value_object), intent(in)    :: b   !< Right operand.
   type(value_object), intent(out)   :: c   !< Result.
   logical,            intent(inout) :: ok  !< Defined.
   real(R8P), parameter              :: BIG = 1.0e150_R8P !< Larger parts are not multiplied (no overflow).
   real(R8P)                         :: ar  !< a, real part.
   real(R8P)                         :: ai  !< a, imaginary part.
   real(R8P)                         :: br  !< b, real part.
   real(R8P)                         :: bi  !< b, imaginary part.
   real(R8P)                         :: f1  !< Division factor.
   real(R8P)                         :: f2  !< Division factor.
   real(R8P)                         :: den !< Division denominator.
   real(R8P)                         :: mag !< Power magnitude.
   real(R8P)                         :: ang !< Power angle.
   real(R8P)                         :: e   !< An exponent.

   c = value_object()
   ar = real_of(a)
   ai = a%im
   br = real_of(b)
   bi = b%im
   if (a%is_string .or. b%is_string) then
      ok = .false.
      return
   endif
   select case (op)
   case (OP_ADD, OP_SUBTRACT)
      if (op == OP_SUBTRACT) then
         br = -br
         bi = -bi
      endif
      call safe_add(ar, br, f1, ok)
      if (ok) call safe_add(ai, bi, f2, ok)
      if (ok) c = complex_value(f1, f2)
   case (OP_MULTIPLY)
      ok = max(abs(ar), abs(ai), abs(br), abs(bi)) < BIG
      if (ok) c = complex_value(ar * br - ai * bi, ar * bi + ai * br)
   case (OP_DIVIDE)
      ! gnuplot's cmplx_divide
      ok = abs(br) + abs(bi) > 0.0_R8P .and. max(abs(ar), abs(ai), abs(br), abs(bi)) < BIG
      if (.not. ok) return
      if (abs(br) >= abs(bi)) then
         f1 = 1.0_R8P
         f2 = bi / br
      else
         f1 = br / bi
         f2 = 1.0_R8P
      endif
      den = br * f1 + bi * f2
      ok = abs(den) > 1.0_R8P / BIG
      if (ok) c = complex_value((ar * f1 + ai * f2) / den, (ai * f1 - ar * f2) / den)
   case (OP_POWER)
      if (ar == 0.0_R8P .and. ai == 0.0_R8P) then
         ! 0**b: 1 for b 0, else 0; undefined for a complex or negative b
         ok = bi == 0.0_R8P .and. br >= 0.0_R8P
         c = value_object(r=merge(1.0_R8P, 0.0_R8P, br == 0.0_R8P))
         return
      endif
      ! the magnitude, its powers checked against overflow
      e = log(magnitude(a)) * abs(br)
      ok = e <= LOG_HUGE
      if (.not. ok) return
      mag = 0.0_R8P
      if (e > LOG_TINY) mag = magnitude(a)**abs(br)
      if (br < 0.0_R8P) then
         ok = mag /= 0.0_R8P
         if (.not. ok) return
         mag = 1.0_R8P / mag
      endif
      if (b%is_int) then
         ang = angle(a) * br
      else
         e = -bi * angle(a)
         ok = e <= LOG_HUGE
         if (.not. ok) return
         if (e > LOG_TINY) then
            mag = mag * exp(e)
         else
            mag = 0.0_R8P
         endif
         ang = br * angle(a) + bi * log(magnitude(a))
      endif
      c = complex_value(mag * cos(ang), mag * sin(ang))
   case (OP_LT)
      c = logical_value(ar < br)
   case (OP_LE)
      c = logical_value(ar <= br)
   case (OP_GT)
      c = logical_value(ar > br)
   case (OP_GE)
      c = logical_value(ar >= br)
   case (OP_EQ)
      c = logical_value(ar == br .and. ai == bi)
   case (OP_NE)
      c = logical_value(ar /= br .or. ai /= bi)
   case default
      ! `%` and atan2 of complex values: undefined
      ok = .false.
   endselect
   endsubroutine complex_binary

   pure recursive subroutine complex_unary(name, a, c, ok)
   !< c = name(a) for a complex argument (or a negative real one of sqrt, log, log10), by gnuplot's formulas
   !< (standard.c); the functions with no complex form here are undefined.
   character(len=*),   intent(in)    :: name !< Function name.
   type(value_object), intent(in)    :: a    !< Argument.
   type(value_object), intent(out)   :: c    !< Result.
   logical,            intent(inout) :: ok   !< Defined.
   real(R8P)                         :: re   !< Real part.
   real(R8P)                         :: im   !< Imaginary part.
   real(R8P)                         :: mag  !< A magnitude.
   real(R8P)                         :: ang  !< An angle.
   real(R8P)                         :: den  !< A denominator.

   c = value_object()
   re = real_of(a)
   im = a%im
   select case (name)
   case ('abs')
      c%r = magnitude(a)
   case ('arg')
      c%r = angle(a)
   case ('real')
      c%r = re
   case ('imag')
      c%r = im
   case ('conj')
      c = complex_value(re, -im)
   case ('sqrt')
      mag = sqrt(magnitude(a))
      if (im == 0.0_R8P) then
         c = complex_value(0.0_R8P, mag)
      else
         ang = angle(a) / 2.0_R8P
         c = complex_value(mag * cos(ang), mag * sin(ang))
      endif
   case ('exp')
      ok = re <= LOG_HUGE
      if (.not. ok) return
      mag = 0.0_R8P
      if (re > LOG_TINY) mag = exp(re)
      c = complex_value(mag * cos(im), mag * sin(im))
   case ('log', 'log10')
      ok = magnitude(a) > 0.0_R8P
      if (.not. ok) return
      c = complex_value(log(magnitude(a)), angle(a))
      if (name == 'log10') c = complex_value(c%r / log(10.0_R8P), c%im / log(10.0_R8P))
   case ('sin', 'cos', 'sinh', 'cosh')
      ok = abs(im) <= LOG_HUGE .and. abs(re) <= LOG_HUGE
      if (.not. ok) return
      select case (name)
      case ('sin')
         c = complex_value(sin(re) * cosh(im), cos(re) * sinh(im))
      case ('cos')
         c = complex_value(cos(re) * cosh(im), -sin(re) * sinh(im))
      case ('sinh')
         c = complex_value(sinh(re) * cos(im), cosh(re) * sin(im))
      case default
         c = complex_value(cosh(re) * cos(im), sinh(re) * sin(im))
      endselect
   case ('tan')
      ok = abs(2.0_R8P * im) <= LOG_HUGE
      if (.not. ok) return
      den = cos(2.0_R8P * re) + cosh(2.0_R8P * im)
      ok = den /= 0.0_R8P
      if (ok) c = complex_value(sin(2.0_R8P * re) / den, sinh(2.0_R8P * im) / den)
   case ('tanh')
      ! gnuplot's f_tanh: +-1 where exp(-|2 re|) underflows
      if (exp(-abs(2.0_R8P * re)) == 0.0_R8P) then
         c = complex_value(sign(1.0_R8P, re), 0.0_R8P)
      else
         den = cosh(2.0_R8P * re) + cos(2.0_R8P * im)
         ok = den /= 0.0_R8P
         if (ok) c = complex_value(sinh(2.0_R8P * re) / den, sin(2.0_R8P * im) / den)
      endif
   case ('asin', 'acos', 'atan', 'asinh', 'acosh', 'atanh')
      call inverse_trig(name, re, im, c, ok)
   case ('int', 'floor', 'ceil', 'sgn')
      ! of the real part, as gnuplot
      call unary(findloc(FUNCTIONS, name, dim=1, kind=I4P), value_object(r=re), c, ok)
   case default
      ok = .false.
   endselect
   endsubroutine complex_unary

   pure subroutine inverse_trig(name, re, im, c, ok)
   !< c = name(re + i im) of the inverse circular and hyperbolic functions, gnuplot 6.0's formulas (standard.c: f_asin,
   !< f_acos, f_atan, f_asinh, f_acosh, f_atanh), their branch cuts and their undefined points included.
   character(len=*),   intent(in)    :: name !< asin, acos, atan, asinh, acosh or atanh.
   real(R8P),          intent(in)    :: re   !< Real part.
   real(R8P),          intent(in)    :: im   !< Imaginary part.
   type(value_object), intent(out)   :: c    !< Result.
   logical,            intent(inout) :: ok   !< Defined.
   real(R8P)                         :: x, y !< The parts the formula reads.
   real(R8P)                         :: alpha, beta, t, u, v, w, z !< gnuplot's intermediates.
   real(R8P)                         :: ysign !< Sign of y.

   c = value_object()
   select case (name)
   case ('asin', 'asinh')
      ! asinh(z) = -i asin(i z): x the negated imaginary part, y the real one
      if (name == 'asin') then
         x = re
         y = im
      else
         x = -im
         y = re
      endif
      ysign = merge(1.0_R8P, -1.0_R8P, y >= 0.0_R8P)
      if (y == 0.0_R8P .and. abs(x) <= 1.0_R8P) then
         if (name == 'asin') then
            c = complex_value(asin(x), 0.0_R8P)
         else
            c = complex_value(0.0_R8P, -asin(x))
         endif
      elseif (name == 'asinh' .and. y == 0.0_R8P) then
         ok = .false.
      elseif (x == 0.0_R8P) then
         alpha = sqrt(1.0_R8P + y * y)
         t = ysign * log(alpha + sqrt(alpha * alpha - 1.0_R8P))
         if (name == 'asin') then
            c = complex_value(0.0_R8P, t)
         else
            c = complex_value(t, 0.0_R8P)
         endif
      else
         beta = sqrt((x + 1.0_R8P) ** 2 + y * y) / 2.0_R8P - sqrt((x - 1.0_R8P) ** 2 + y * y) / 2.0_R8P
         if (name == 'asin' .and. beta > 1.0_R8P) beta = 1.0_R8P
         alpha = sqrt((x + 1.0_R8P) ** 2 + y * y) / 2.0_R8P + sqrt((x - 1.0_R8P) ** 2 + y * y) / 2.0_R8P
         t = ysign * log(alpha + sqrt(alpha * alpha - 1.0_R8P))
         if (name == 'asin') then
            c = complex_value(asin(beta), t)
         else
            c = complex_value(t, -asin(beta))
         endif
      endif
   case ('acos')
      x = re
      y = im
      if (y == 0.0_R8P .and. abs(x) <= 1.0_R8P) then
         c = complex_value(acos(x), 0.0_R8P)
      else
         alpha = sqrt((x + 1.0_R8P) ** 2 + y * y) / 2.0_R8P + sqrt((x - 1.0_R8P) ** 2 + y * y) / 2.0_R8P
         beta = sqrt((x + 1.0_R8P) ** 2 + y * y) / 2.0_R8P - sqrt((x - 1.0_R8P) ** 2 + y * y) / 2.0_R8P
         beta = max(-1.0_R8P, min(1.0_R8P, beta))
         ysign = merge(1.0_R8P, -1.0_R8P, y >= 0.0_R8P)
         c = complex_value(acos(beta), -ysign * log(alpha + sqrt(alpha * alpha - 1.0_R8P)))
      endif
   case ('acosh')
      x = re
      y = im
      if (y == 0.0_R8P .and. abs(x) <= 1.0_R8P) then
         c = complex_value(0.0_R8P, acos(x))
      elseif (y == 0.0_R8P .and. x > 1.0_R8P) then
         c = complex_value(log(x + sqrt(x * x - 1.0_R8P)), 0.0_R8P)
      else
         alpha = sqrt((x + 1.0_R8P) ** 2 + y * y) / 2.0_R8P + sqrt((x - 1.0_R8P) ** 2 + y * y) / 2.0_R8P
         beta = sqrt((x + 1.0_R8P) ** 2 + y * y) / 2.0_R8P - sqrt((x - 1.0_R8P) ** 2 + y * y) / 2.0_R8P
         c = complex_value(log(alpha + sqrt(alpha * alpha - 1.0_R8P)), merge(-1.0_R8P, 1.0_R8P, y < 0.0_R8P) * &
                           acos(beta))
      endif
   case default
      ! atan, atanh (atanh(z) = -i atan(i z))
      if (name == 'atan') then
         x = re
         y = im
      else
         x = -im
         y = re
      endif
      if (y == 0.0_R8P) then
         if (name == 'atan') then
            c = complex_value(atan(x), 0.0_R8P)
         else
            c = complex_value(0.0_R8P, -atan(x))
         endif
      elseif (x == 0.0_R8P .and. abs(y) >= 1.0_R8P) then
         ok = .false.
      else
         if (x >= 0.0_R8P) then
            u = x
            v = y
         else
            u = -x
            v = -y
         endif
         z = atan(2.0_R8P * u / (1.0_R8P - u * u - v * v))
         w = log((u * u + (v + 1.0_R8P) ** 2) / (u * u + (v - 1.0_R8P) ** 2)) / 4.0_R8P
         if (z < 0.0_R8P) z = z + 2.0_R8P * (2.0_R8P * atan(1.0_R8P))
         if (x < 0.0_R8P) then
            z = -z
            w = -w
         endif
         if (name == 'atan') then
            c = complex_value(0.5_R8P * z, w)
         else
            c = complex_value(w, -0.5_R8P * z)
         endif
      endif
   endselect
   endsubroutine inverse_trig

   pure subroutine safe_add(x, y, z, ok)
   !< z = x + y, undefined on overflow.
   real(R8P), intent(in)    :: x  !< Addend.
   real(R8P), intent(in)    :: y  !< Addend.
   real(R8P), intent(out)   :: z  !< Sum.
   logical,   intent(inout) :: ok !< Defined.

   z = 0.0_R8P
   ! only operands of the same sign can overflow
   ok = .not. (sign(1.0_R8P, x) == sign(1.0_R8P, y) .and. abs(y) > HUGE_REAL - abs(x))
   if (ok) z = x + y
   endsubroutine safe_add

   pure function divisible(x, y) result(ok)
   !< Whether x / y is finite.
   real(R8P), intent(in) :: x  !< Dividend.
   real(R8P), intent(in) :: y  !< Divisor.
   logical               :: ok !< Finite quotient.

   ok = y /= 0.0_R8P
   if (ok .and. abs(y) < 1.0_R8P) ok = abs(x) <= HUGE_REAL * abs(y)
   endfunction divisible

   pure subroutine safe_power(x, y, z, ok)
   !< z = x ** y on reals; undefined when complex (negative base, fractional exponent), infinite or overflowing.
   real(R8P), intent(in)    :: x   !< Base.
   real(R8P), intent(in)    :: y   !< Exponent.
   real(R8P), intent(out)   :: z   !< Power.
   logical,   intent(inout) :: ok  !< Defined.
   real(R8P)                :: t   !< log(|x|).
   logical                  :: odd !< Odd integer exponent.

   z = 0.0_R8P
   if (x == 0.0_R8P) then
      ok = y >= 0.0_R8P
      if (y == 0.0_R8P) z = 1.0_R8P
      return
   endif
   if (x < 0.0_R8P .and. y /= aint(y)) then
      ok = .false.
      return
   endif
   ! reals of magnitude 2**53 and more are even integers
   odd = .false.
   if (x < 0.0_R8P .and. abs(y) < 2.0_R8P**53) odd = mod(y, 2.0_R8P) /= 0.0_R8P
   t = log(abs(x))
   if (abs(t) > 1.0_R8P) then
      if (abs(y) > HUGE_REAL / abs(t)) then
         ! |y*t| beyond any real: an overflow, or a result below the smallest real
         ok = sign(1.0_R8P, y) /= sign(1.0_R8P, t)
         return
      endif
   endif
   ok = y * t <= LOG_HUGE
   if (.not. ok) return
   if (y * t > LOG_TINY) z = abs(x)**y
   if (odd) z = -z
   endsubroutine safe_power

   pure function closing(text, open) result(k)
   !< Position of the parenthesis closing the one at `open` in `text` (quotes skipped), 0 if none.
   character(len=*), intent(in) :: text  !< Text.
   integer(I4P),     intent(in) :: open  !< Opening parenthesis.
   integer(I4P)                 :: k     !< Closing parenthesis.
   integer(I4P)                 :: nest  !< Nesting.
   character(len=1)             :: quote !< Open quote, blank if none.

   nest = 0_I4P
   quote = ' '
   do k = open, len(text, kind=I4P)
      if (quote /= ' ') then
         if (text(k:k) == quote) quote = ' '
         cycle
      endif
      select case (text(k:k))
      case ('"', "'")
         quote = text(k:k)
      case ('(', '[', '{')
         nest = nest + 1_I4P
      case (')', ']', '}')
         nest = nest - 1_I4P
         if (nest == 0_I4P) return
      endselect
   enddo
   k = 0_I4P
   endfunction closing

   pure function top_comma(text) result(k)
   !< Position of the first comma of `text` outside quotes and brackets, 0 if none.
   character(len=*), intent(in) :: text  !< Text.
   integer(I4P)                 :: k     !< Comma.
   integer(I4P)                 :: nest  !< Nesting.
   character(len=1)             :: quote !< Open quote, blank if none.

   nest = 0_I4P
   quote = ' '
   do k = 1_I4P, len(text, kind=I4P)
      if (quote /= ' ') then
         if (text(k:k) == quote) quote = ' '
         cycle
      endif
      select case (text(k:k))
      case ('"', "'")
         quote = text(k:k)
      case ('(', '[', '{')
         nest = nest + 1_I4P
      case (')', ']', '}')
         nest = nest - 1_I4P
      case (',')
         if (nest == 0_I4P) return
      endselect
   enddo
   k = 0_I4P
   endfunction top_comma

   pure function split_list(string, sep) result(list)
   !< gnuplot 6.0's split: the pieces of `string` between occurrences of `sep` (each kept, blanks too), or its words
   !< for a blank or empty `sep` (runs of white space between them); none for an empty `string`.
   character(len=*), intent(in)    :: string   !< String.
   character(len=*), intent(in)    :: sep      !< Separator.
   type(value_list)                :: list     !< Pieces, strings.
   character(len=*), parameter     :: WHITE = ' '//achar(9)//achar(10)//achar(11)//achar(12)//achar(13) !< isspace.
   type(value_object), allocatable :: items(:) !< Pieces.
   integer(I4P)                    :: i        !< Position.
   integer(I4P)                    :: j        !< End of a piece.

   allocate(items(0))
   i = 1_I4P
   if (len(string) > 0) then
      if (len(sep) == 0 .or. sep == ' ') then
         do
            j = verify(string(i:), WHITE, kind=I4P)
            if (j == 0_I4P) exit
            i = i + j - 1_I4P
            j = scan(string(i:), WHITE, kind=I4P)
            if (j == 0_I4P) then
               call push_value(items, string_value(string(i:)))
               exit
            endif
            call push_value(items, string_value(string(i:i + j - 2_I4P)))
            i = i + j - 1_I4P
         enddo
      else
         do
            j = index(string(i:), sep, kind=I4P)
            if (j == 0_I4P) then
               call push_value(items, string_value(string(i:)))
               exit
            endif
            call push_value(items, string_value(string(i:i + j - 2_I4P)))
            i = i + j - 1_I4P + len(sep, kind=I4P)
            if (i > len(string, kind=I4P)) exit
         enddo
      endif
   endif
   allocate(list%set(size(items)))
   list%set = .true.
   call move_alloc(items, list%items)
   endfunction split_list

   pure function string_value(text) result(a)
   !< String value.
   character(len=*), intent(in) :: text !< Text.
   type(value_object)           :: a    !< Value.

   a%is_string = .true.
   a%s = text
   endfunction string_value

   pure function number_text(a) result(text)
   !< `a` as text: a string as it is, an integer in decimal, a real as gnuplot's `print` (`%.15g`, `.0` if integral).
   type(value_object), intent(in) :: a    !< Value.
   character(len=:), allocatable  :: text !< Text.

   if (a%is_string) then
      text = a%s
   elseif (a%is_int) then
      text = int_str(a%i)
   elseif (a%im /= 0.0_R8P) then
      ! gnuplot's complex value
      text = '{'//gnuplot_real(a%r)//', '//gnuplot_real(a%im)//'}'
   else
      text = gnuplot_real(a%r)
   endif
   endfunction number_text

   pure function undefined_value() result(a)
   !< gnuplot's undefined value (by components: nvfortran 26.9 crashes on its constructor here).
   type(value_object) :: a !< Value.

   a%is_undef = .true.
   endfunction undefined_value

   pure subroutine random_next(a, rand_seeds, ok, error)
   !< gnuplot 6.0's rand(x) on `a`, replaced by its value: x = 0 the next number of L'Ecuyer's combined generator (from
   !< seeds 1234567890), x < 0 the generator reset first, x > 0 an integer seed first; another x is "Illegal seed value".
   !< `rand_seeds` the generator's state (the interpreter's).
   type(value_object), intent(inout) :: a     !< Argument, then value.
   integer(I8P),       intent(inout) :: rand_seeds(2) !< Generator state.
   logical,            intent(inout) :: ok    !< Defined.
   integer(I4P),       intent(inout) :: error !< Type error.
   real(R8P)                         :: x     !< Argument.
   integer(I8P)                      :: k     !< Quotient.
   integer(I8P)                      :: z     !< Combined value.

   if (a%is_string) then
      ok = .false.
      error = E_NONNUMERIC
      return
   endif
   x = real_of(a)
   if (x /= 0.0_R8P) then
      if (x /= aint(x) .or. x > 2147483647.0_R8P) then
         ok = .false.
         error = E_SEED
         return
      endif
      if (x < 0.0_R8P) then
         rand_seeds = 1234567890_I8P
      else
         rand_seeds = int(x, I8P)
      endif
   endif
   k = rand_seeds(1) / 53668_I8P
   rand_seeds(1) = 40014_I8P * (rand_seeds(1) - k * 53668_I8P) - k * 12211_I8P
   if (rand_seeds(1) < 0_I8P) rand_seeds(1) = rand_seeds(1) + 2147483563_I8P
   k = rand_seeds(2) / 52774_I8P
   rand_seeds(2) = 40692_I8P * (rand_seeds(2) - k * 52774_I8P) - k * 3791_I8P
   if (rand_seeds(2) < 0_I8P) rand_seeds(2) = rand_seeds(2) + 2147483399_I8P
   z = rand_seeds(1) - rand_seeds(2)
   if (z < 1_I8P) z = z + 2147483562_I8P
   a = value_object(r=4.656613057e-10_R8P * real(z, R8P))
   endsubroutine random_next

   pure function operands(op, nargs) result(n)
   !< Stack values the operation `op` reads (`nargs`, its `v%i`, for a string function call), 0 for those that only
   !< move them (a load, a call's arguments, a return).
   integer(I4P), intent(in) :: op    !< Operation code.
   integer(I4P), intent(in) :: nargs !< Arguments of OP_CALL.
   integer(I4P)             :: n     !< Values read.

   select case (op)
   case (OP_COLUMN_OF, OP_STRCOL, OP_COLUMNHEAD, OP_NEGATE, OP_NOT, OP_TRUTH, OP_FUNCTION, OP_JUMP_UNLESS, &
         OP_AND_JUMP, OP_OR_JUMP, OP_ELEMENT, OP_BNOT, OP_RAND, OP_FETCH_ELEMENT)
      n = 1_I4P
   case (OP_TIMECOLUMN, OP_ADD:OP_NE, OP_CONCAT:OP_STRNE, OP_BAND:OP_SHR)
      n = 2_I4P
   case (OP_SUBSTRING)
      n = 3_I4P
   case (OP_CALL)
      n = nargs
   case default
      n = 0_I4P
   endselect
   endfunction operands

   pure subroutine bitwise(op, a, b, c, ok, error)
   !< `c = a op b` for the bitwise operators, of integers only (gnuplot: "non-integer passed to boolean operator"); the
   !< shifts as gnuplot's on x86: the count modulo 64, `>>` logical.
   integer(I4P),       intent(in)    :: op    !< Operation code.
   type(value_object), intent(in)    :: a     !< Left operand.
   type(value_object), intent(in)    :: b     !< Right operand.
   type(value_object), intent(out)   :: c     !< Result.
   logical,            intent(inout) :: ok    !< Defined.
   integer(I4P),       intent(inout) :: error !< Type error.
   integer(I4P)                      :: count !< Shift count.

   c = value_object()
   if (.not. (a%is_int .and. b%is_int) .or. a%is_string .or. b%is_string) then
      ok = .false.
      error = E_BITWISE
      return
   endif
   count = int(modulo(b%i, 64_I8P), I4P)
   select case (op)
   case (OP_BAND)
      c = int_value(iand(a%i, b%i))
   case (OP_BOR)
      c = int_value(ior(a%i, b%i))
   case (OP_BXOR)
      c = int_value(ieor(a%i, b%i))
   case (OP_SHL)
      c = int_value(shiftl(a%i, count))
   case default
      c = int_value(shiftr(a%i, count))
   endselect
   endsubroutine bitwise

   pure function error_text(error, host) result(text)
   !< Message of a type error; a function block's from the `host` that ran it.
   integer(I4P),           intent(in)           :: error !< Error code.
   class(expression_host), intent(in), optional :: host  !< Interpreter.
   character(len=:), allocatable                :: text  !< Message.

   select case (error)
   case (E_NONNUMERIC)
      text = 'non-numeric string found where a numeric expression was expected'
   case (E_NOTSTRING)
      text = 'a string operator or function applied to a number'
   case (E_BOOLEAN)
      text = 'a string used as a condition'
   case (E_FORMAT)
      text = 'unsupported or invalid format specifier'
   case (E_STRING_ARG)
      text = 'sprintf: a string printed with a numeric format'
   case (E_NUMBER_ARG)
      text = 'sprintf: a number printed with a string format'
   case (E_INDEX)
      text = 'array index out of range'
   case (E_UNSET)
      text = 'array element without a value'
   case (E_DEPTH)
      text = 'recursion depth limit exceeded'
   case (E_BITWISE)
      text = 'non-integer passed to boolean operator'
   case (E_BLOCK)
      text = 'function blocks run in a script'
      if (present(host)) then
         text = 'function block'
         if (allocated(host%block_message)) text = host%block_message
      endif
   case (E_UNDEF)
      text = 'undefined value'
   case (E_UNINIT)
      text = 'uninitialized user variable'
   case (E_SEED)
      text = 'Illegal seed value'
   case (E_ORDER)
      text = 'the order of besjn, besyn, besin and expint must be an integer'
   case (E_NOVAR)
      text = 'undefined variable'
   case (E_NOVOXEL)
      text = 'no active voxel grid'
   case (E_BRANCH)
      text = 'k must be integer'
   case (E_INTEGER_Z)
      text = 'z must be real or complex'
   case default
      text = 'undefined value'
   endselect
   endfunction error_text

   pure subroutine special(f, args, c, ok, error)
   !< `c` = special function `f` (MATH_FUNCTIONS) of `args`: strings read as numbers; an order (besjn, besyn, besin,
   !< expint) must be an integer, as gnuplot (E_ORDER); undefined (`ok` false) where gnuplot's is, and for a NaN or an
   !< infinity.
   integer(I4P),       intent(in)    :: f       !< Function.
   type(value_object), intent(inout) :: args(:) !< Arguments.
   type(value_object), intent(out)   :: c       !< Value.
   logical,            intent(inout) :: ok      !< Defined.
   integer(I4P),       intent(inout) :: error   !< Type error.
   real(R8P)                         :: x(3)    !< Arguments, real.
   real(R8P)                         :: r       !< Value.
   logical                           :: is_int  !< Integer value.
   integer(I4P)                      :: k       !< Counter.

   c = value_object()
   x = 0.0_R8P
   do k = 1_I4P, size(args, kind=I4P)
      if (args(k)%is_string) call numeric(args(k), ok, error)
      if (.not. ok) return
      x(k) = real_of(args(k))
   enddo
   if (len(math_order(f)) > 0) then
      if (.not. args(1)%is_int) then
         ok = .false.
         error = E_ORDER
         return
      endif
   endif
   ! the inverse hyperbolic functions of a complex argument (acosh of a real below 1 too): gnuplot's complex values
   select case (trim(MATH_FUNCTIONS(f)))
   case ('cerf', 'cdawson', 'faddeeva')
      ! libcerf's complex functions of a complex argument; an infinite or NaN part undefined
      block
         complex(R8P) :: z !< Argument.
         complex(R8P) :: w !< Value.

         z = cmplx(x(1), args(1)%im, R8P)
         select case (trim(MATH_FUNCTIONS(f)))
         case ('cerf')
            w = cerf_cerf(z)
         case ('cdawson')
            w = cerf_cdawson(z)
         case default
            w = cerf_w(z)
         endselect
         ok = ieee_is_finite(real(w, R8P)) .and. ieee_is_finite(aimag(w))
         if (ok) c = complex_value(real(w, R8P), aimag(w))
      endblock
      return
   case ('LambertW', 'lnGamma', 'Sign', 'zeta', 'igamma')
      ! complexfun.c's functions of a complex argument (zeta and igamma of real ones stay foresight_specfun's and
      ! foresight_gammafun's ports); LambertW and lnGamma refuse an integer argument, as gnuplot
      cfun: block
         complex(R8P) :: z !< Argument.
         complex(R8P) :: w !< Value.

         z = cmplx(x(1), args(1)%im, R8P)
         select case (trim(MATH_FUNCTIONS(f)))
         case ('LambertW')
            if (args(1)%is_int .or. .not. args(2)%is_int) then
               ok = .false.
               error = merge(E_INTEGER_Z, E_BRANCH, args(1)%is_int)
               return
            endif
            w = cf_lambertw(z, int(args(2)%i, I4P))
         case ('lnGamma')
            if (args(1)%is_int) then
               ok = .false.
               error = E_INTEGER_Z
               return
            endif
            w = cf_lngamma(z)
         case ('Sign')
            w = cf_sign(z)
         case ('zeta')
            if (args(1)%im == 0.0_R8P) exit cfun
            w = cf_zeta(z)
         case default
            ! real arguments, x >= 0: foresight_gammafun's port (a real value); x < 0 complex, as gnuplot's
            if (args(1)%im == 0.0_R8P .and. args(2)%im == 0.0_R8P .and. x(2) >= 0.0_R8P) exit cfun
            call cf_igamma(z, cmplx(x(2), args(2)%im, R8P), w, ok)
            if (.not. ok) return
         endselect
         ok = ieee_is_finite(real(w, R8P)) .and. ieee_is_finite(aimag(w))
         if (ok) c = complex_value(real(w, R8P), aimag(w))
         return
      endblock cfun
   case ('asinh', 'acosh', 'atanh')
      if (args(1)%im /= 0.0_R8P .or. (trim(MATH_FUNCTIONS(f)) == 'acosh' .and. x(1) < 1.0_R8P)) then
         call inverse_trig(trim(MATH_FUNCTIONS(f)), x(1), args(1)%im, c, ok)
         return
      endif
   endselect
   call math_function(f, x(1:size(args)), args(1)%i, r, is_int, ok)
   if (.not. ok) return
   if (is_int) then
      c = int_value(int(r, I8P))
   else
      c%r = r
   endif
   endsubroutine special

   pure subroutine numeric(a, ok, error)
   !< Replace the string `a` by its leading number, as gnuplot reads a string in arithmetic: blanks, a sign, `0x` and hex
   !< digits, or digits with a point and a lower case `e` exponent (an integer without point nor exponent); the rest is
   !< ignored. No number: `ok` false, E_NONNUMERIC.
   type(value_object), intent(inout) :: a     !< Value.
   logical,            intent(inout) :: ok    !< Defined.
   integer(I4P),       intent(inout) :: error !< Type error.
   character(len=:), allocatable     :: t     !< The string.
   integer(I4P)                      :: i     !< Character counter.
   integer(I4P)                      :: first !< Number start.
   integer(I4P)                      :: j     !< Exponent start.
   integer(I4P)                      :: n     !< Length.
   integer(I4P)                      :: ndigits !< Digits read.
   integer(I4P)                      :: lead    !< Integer digits, leading zeros excluded.
   integer(I4P)                      :: x       !< Exponent part.
   integer(I4P)                      :: ios   !< Conversion status.
   integer(I8P)                      :: h     !< Hexadecimal value.
   logical                           :: is_real !< Point or exponent.
   logical                           :: minus !< Negative.
   character(len=3)                  :: word  !< Three letters, lower case.

   if (.not. a%is_string) return
   t = a%s
   a = value_object()
   n = len(t, kind=I4P)
   i = 1_I4P
   do while (i <= n)
      if (scan(t(i:i), ' '//achar(9)//new_line('a')) == 0) exit
      i = i + 1_I4P
   enddo
   first = i
   minus = .false.
   if (i <= n) then
      if (scan(t(i:i), '+-') > 0) then
         minus = t(i:i) == '-'
         i = i + 1_I4P
      endif
   endif
   if (i + 1_I4P < n) then
      if ((t(i:i + 1_I4P) == '0x' .or. t(i:i + 1_I4P) == '0X') .and. &
          scan(t(i + 2_I4P:i + 2_I4P), '0123456789abcdefABCDEF') > 0) then
         i = i + 2_I4P
         h = 0_I8P
         do while (i <= n)
            if (scan(t(i:i), '0123456789abcdefABCDEF') == 0) exit
            if (h > MOST / 16_I8P) then
               ok = .false.
               error = E_NONNUMERIC
               return
            endif
            h = h * 16_I8P + int(index('0123456789abcdef', to_lower(t(i:i))) - 1, I8P)
            i = i + 1_I4P
         enddo
         if (minus) h = -h
         a = int_value(h)
         return
      endif
   endif
   ! inf, infinity and nan in any case (C's strtod, gnuplot's reading)
   if (i + 2_I4P <= n) then
      word = to_lower(t(i:i))//to_lower(t(i + 1_I4P:i + 1_I4P))//to_lower(t(i + 2_I4P:i + 2_I4P))
      if (word == 'inf') then
         a = value_object(r=ieee_value(1.0_R8P, ieee_positive_inf))
         if (minus) a%r = -a%r
         return
      elseif (word == 'nan') then
         a = value_object(r=ieee_value(1.0_R8P, ieee_quiet_nan))
         return
      endif
   endif
   ndigits = 0_I4P
   lead = 0_I4P
   x = 0_I4P
   is_real = .false.
   do while (i <= n)
      if (scan(t(i:i), '0123456789') == 0) exit
      ndigits = ndigits + 1_I4P
      if (lead > 0_I4P .or. t(i:i) /= '0') lead = lead + 1_I4P
      i = i + 1_I4P
   enddo
   if (i <= n) then
      if (t(i:i) == '.') then
         is_real = .true.
         i = i + 1_I4P
         do while (i <= n)
            if (scan(t(i:i), '0123456789') == 0) exit
            ndigits = ndigits + 1_I4P
            i = i + 1_I4P
         enddo
      endif
   endif
   if (ndigits == 0_I4P) then
      ok = .false.
      error = E_NONNUMERIC
      return
   endif
   if (i < n) then
      if (t(i:i) == 'e') then
         if (scan(t(i + 1_I4P:i + 1_I4P), '0123456789') > 0) then
            is_real = .true.
            i = i + 1_I4P
         elseif (i + 1_I4P < n .and. scan(t(i + 1_I4P:i + 1_I4P), '+-') > 0) then
            if (scan(t(i + 2_I4P:i + 2_I4P), '0123456789') > 0) then
               is_real = .true.
               i = i + 2_I4P
            endif
         endif
         if (is_real) then
            j = i
            do while (i <= n)
               if (scan(t(i:i), '0123456789') == 0) exit
               i = i + 1_I4P
            enddo
            ! the exponent, capped: only its size matters below
            if (i - j > 4_I4P) then
               x = 9999_I4P
            else
               read(t(j:i - 1_I4P), *) x
            endif
            if (t(j - 1_I4P:j - 1_I4P) == '-') x = -x
         endif
      endif
   endif
   ios = 1_I4P
   if (.not. is_real) then
      read(t(first:i - 1_I4P), *, iostat=ios) a%i
      a%is_int = ios == 0_I4P
   endif
   if (ios /= 0_I4P) then
      ! an internal read cannot overflow once the decimal exponent is in range: beyond it, undefined, as an overflow
      if (lead + x > 308_I4P) then
         ok = .false.
      elseif (lead + x < -340_I4P) then
         a%r = 0.0_R8P
      else
         read(t(first:i - 1_I4P), *, iostat=ios) a%r
         ok = ios == 0_I4P
      endif
      if (.not. ok) error = E_NONNUMERIC
   endif
   endsubroutine numeric

   pure subroutine condition(a, ok, error)
   !< A condition must be a number: a string is an error (gnuplot: non-integer passed to boolean operator).
   type(value_object), intent(in)    :: a     !< Value.
   logical,            intent(inout) :: ok    !< Defined.
   integer(I4P),       intent(inout) :: error !< Type error.

   if (a%is_string) then
      ok = .false.
      error = E_BOOLEAN
   endif
   endsubroutine condition

   pure subroutine string_binary(op, a, b, c, ok, error)
   !< c = a . b (`a` a string, `b` a string or an integer), a eq b, a ne b (strings).
   integer(I4P),       intent(in)    :: op    !< Operation code.
   type(value_object), intent(in)    :: a     !< Left operand.
   type(value_object), intent(in)    :: b     !< Right operand.
   type(value_object), intent(out)   :: c     !< Result.
   logical,            intent(inout) :: ok    !< Defined.
   integer(I4P),       intent(inout) :: error !< Type error.

   c = value_object()
   if (.not. a%is_string) then
      ok = .false.
   elseif (op == OP_CONCAT) then
      if (b%is_string) then
         c = string_value(a%s//b%s)
      elseif (b%is_int) then
         c = string_value(a%s//int_str(b%i))
      else
         ok = .false.
      endif
   elseif (.not. b%is_string) then
      ok = .false.
   else
      c = logical_value((a%s == b%s .and. len(a%s) == len(b%s)) .eqv. op == OP_STREQ)
   endif
   if (.not. ok) error = E_NOTSTRING
   endsubroutine string_binary

   pure subroutine substring(a, first, last, c, ok, error)
   !< c = a[first:last], 1-based, the ends clamped to the string, empty if they cross.
   type(value_object), intent(in)    :: a     !< String.
   type(value_object), intent(in)    :: first !< First character.
   type(value_object), intent(in)    :: last  !< Last character.
   type(value_object), intent(out)   :: c     !< Result.
   logical,            intent(inout) :: ok    !< Defined.
   integer(I4P),       intent(inout) :: error !< Type error.
   integer(I8P)                      :: i     !< First, clamped.
   integer(I8P)                      :: j     !< Last, clamped.

   c = value_object()
   if (.not. a%is_string) then
      ok = .false.
      error = E_NOTSTRING
      return
   endif
   call whole(first, i, ok, error)
   call whole(last, j, ok, error)
   if (.not. ok) return
   i = max(1_I8P, i)
   j = min(int(len(a%s), I8P), j)
   if (i > j) then
      c = string_value('')
   else
      c = string_value(a%s(i:j))
   endif
   endsubroutine substring

   pure subroutine whole(a, i, ok, error)
   !< Integer value of `a` (a real truncated, a string read as a number), for indices and counts.
   type(value_object), intent(in)    :: a     !< Value.
   integer(I8P),       intent(out)   :: i     !< Integer.
   logical,            intent(inout) :: ok    !< Defined.
   integer(I4P),       intent(inout) :: error !< Type error.
   type(value_object)                :: b     !< Number.

   i = 0_I8P
   b = a
   if (b%is_string) call numeric(b, ok, error)
   if (.not. ok) return
   if (b%is_int) then
      i = b%i
   elseif (abs(b%r) < INT_LIMIT) then
      i = int(b%r, I8P)
   elseif (b%r > 0.0_R8P) then
      i = MOST
   else
      i = LEAST
   endif
   endsubroutine whole

   pure subroutine string_function(f, args, c, ok, error)
   !< c = STRING_FUNCTIONS(f)(args), as gnuplot's.
   integer(I4P),       intent(in)    :: f       !< Function index.
   type(value_object), intent(in)    :: args(:) !< Arguments.
   type(value_object), intent(out)   :: c       !< Result.
   logical,            intent(inout) :: ok      !< Defined.
   integer(I4P),       intent(inout) :: error   !< Type error.
   character(len=:), allocatable     :: label   !< gprintf text.
   character(len=:), allocatable     :: sup     !< gprintf superscript.
   integer(I8P)                      :: n       !< Integer argument.
   integer(I8P)                      :: mant    !< gprintf mantissa.
   integer(I4P)                      :: e       !< gprintf exponent.
   type(value_object)                :: x       !< Numeric argument.

   c = value_object()
   ! the string arguments (sprintf and gprintf check their own)
   select case (trim(STRING_FUNCTIONS(f)))
   case ('strlen', 'substr', 'words', 'word', 'trim', 'strftime', 'rgbcolor')
      ok = args(1)%is_string
   case ('strptime')
      ok = args(1)%is_string .and. args(2)%is_string
   case ('strstrt')
      ok = args(1)%is_string .and. args(2)%is_string
   endselect
   if (.not. ok) then
      error = E_NOTSTRING
      return
   endif
   select case (trim(STRING_FUNCTIONS(f)))
   case ('sprintf')
      call sprintf_value(args, c, ok, error)
   case ('gprintf')
      if (.not. args(1)%is_string) then
         ok = .false.
         error = E_NOTSTRING
         return
      endif
      if (len(format_check(args(1)%s)) > 0) then
         ok = .false.
         error = E_FORMAT
         return
      endif
      x = args(2)
      if (x%is_string) call numeric(x, ok, error)
      if (.not. ok) return
      call decimal_of(real_of(x), mant, e)
      ! gnuplot's gprintf function passes 10 as the log10 of the base of %l and %L
      call format_value(args(1)%s, mant, e, 10.0_R8P, label, sup)
      ! the exponent of %h as gnuplot's enhanced text
      if (len(sup) > 0) label = label//'^{'//sup//'}'
      c = string_value(label)
   case ('strlen')
      c = int_value(int(len(args(1)%s), I8P))
   case ('rgbcolor')
      ! gnuplot's: the 24-bit RGB of a color name or "#RRGGBB", alpha (transparency) in the top byte of "#AARRGGBB"
      block
         character(len=:), allocatable :: svg  !< SVG color, #rrggbb or #rrggbbaa (opacity).
         integer(I8P)                  :: rgb  !< Value.
         integer(I4P)                  :: ios  !< Read status.
         logical                       :: known !< A color.

         call gnuplot_color(args(1)%s, svg, known)
         rgb = 0_I8P
         if (svg == 'white') rgb = 16777215_I8P
         if (known .and. len(svg) >= 7) then
            read(svg(2:7), '(Z6)', iostat=ios) rgb
            if (len(svg) == 9) then
               read(svg(8:9), '(Z2)', iostat=ios) n
               rgb = rgb + ishft(255_I8P - n, 24)
            endif
         endif
         c = int_value(rgb)
      endblock
   case ('substr')
      call substring(args(1), args(2), args(3), c, ok, error)
   case ('strstrt')
      c = int_value(int(index(args(1)%s, args(2)%s), I8P))
   case ('words')
      c = int_value(int(count_words(args(1)%s), I8P))
   case ('word')
      call whole(args(2), n, ok, error)
      if (ok) c = string_value(nth_word(args(1)%s, n))
   case ('trim')
      c = string_value(trim_blanks(args(1)%s))
   case ('strftime')
      x = args(2)
      if (x%is_string) call numeric(x, ok, error)
      if (.not. ok) return
      c = string_value(strftime(args(1)%s, real_of(x)))
   case ('strptime')
      block
         real(R8P) :: t       !< Time read.
         logical   :: matched !< Text matched.

         call strptime(args(1)%s, args(2)%s, t, matched)
         ok = matched
         if (ok) c = value_object(r=t)
      endblock
   endselect
   endsubroutine string_function

   pure subroutine sprintf_value(args, c, ok, error)
   !< gnuplot's `sprintf(format, ...)`: each C conversion takes the next argument (`%s` a string, the others a number:
   !< `d i u o x X c` its integer part, `f F e E g G` its real value), `%%` is `%`; once the arguments are used up the
   !< rest of the format is copied as it is, extra arguments are ignored.
   type(value_object), intent(in)    :: args(:) !< Format and values.
   type(value_object), intent(out)   :: c       !< Result.
   logical,            intent(inout) :: ok      !< Defined.
   integer(I4P),       intent(inout) :: error   !< Type error.
   character(len=:), allocatable     :: format  !< Format.
   character(len=:), allocatable     :: text    !< Result text.
   character(len=:), allocatable     :: flags   !< Conversion flags.
   character(len=1)                  :: type    !< Conversion type.
   integer(I4P)                      :: width   !< Field width.
   integer(I4P)                      :: prec    !< Precision, -1 if absent.
   integer(I4P)                      :: i       !< Format position.
   integer(I4P)                      :: j       !< Field start.
   integer(I4P)                      :: k       !< Next argument.
   integer(I8P)                      :: v       !< Integer value.
   type(value_object)                :: x       !< Argument.

   c = value_object()
   if (.not. args(1)%is_string) then
      ok = .false.
      error = E_NOTSTRING
      return
   endif
   format = args(1)%s
   text = ''
   k = 2_I4P
   i = 1_I4P
   do while (i <= len(format, kind=I4P))
      if (format(i:i) /= '%') then
         text = text//format(i:i)
         i = i + 1_I4P
         cycle
      endif
      if (i == len(format, kind=I4P)) then
         text = text//'%'
         exit
      endif
      if (format(i + 1_I4P:i + 1_I4P) == '%') then
         text = text//'%'
         i = i + 2_I4P
         cycle
      endif
      if (k > size(args, kind=I4P)) then
         ! no argument left: the conversion stays as written
         text = text//'%'
         i = i + 1_I4P
         cycle
      endif
      i = i + 1_I4P
      j = i
      do while (i <= len(format, kind=I4P))
         if (scan(format(i:i), '-+ 0#') == 0) exit
         i = i + 1_I4P
      enddo
      flags = format(j:i - 1_I4P)
      call digits_at(i, width)
      prec = -1_I4P
      if (i <= len(format, kind=I4P)) then
         if (format(i:i) == '.') then
            i = i + 1_I4P
            call digits_at(i, prec)
            prec = max(0_I4P, prec)
         endif
      endif
      if (i > len(format, kind=I4P) .or. width < 0_I4P .or. prec > 999_I4P) then
         ok = .false.
         error = E_FORMAT
         return
      endif
      type = format(i:i)
      i = i + 1_I4P
      x = args(k)
      k = k + 1_I4P
      if (type == 's') then
         if (.not. x%is_string) then
            ok = .false.
            error = E_NUMBER_ARG
            return
         endif
         text = text//c_string(flags, width, prec, x%s)
      elseif (scan(type, 'diouxXcfFeEgG') > 0) then
         if (x%is_string) then
            ok = .false.
            error = E_STRING_ARG
            return
         endif
         if (scan(type, 'diouxXc') > 0) then
            if (x%is_int) then
               v = x%i
            elseif (abs(x%r) < INT_LIMIT) then
               v = int(x%r, I8P)
            else
               v = LEAST
            endif
            text = text//c_integer(flags, width, prec, type, v)
         else
            text = text//c_real(flags, width, prec, type, real_of(x))
         endif
      else
         ok = .false.
         error = E_FORMAT
         return
      endif
   enddo
   c = string_value(text)
   contains
      pure subroutine digits_at(at, number)
      !< The decimal number starting at `at` (advanced past it), 0 if none; -1 if longer than 3 digits.
      integer(I4P), intent(inout) :: at     !< Position.
      integer(I4P), intent(out)   :: number !< Number.
      integer(I4P)                :: start  !< First digit.

      number = 0_I4P
      start = at
      do while (at <= len(format, kind=I4P))
         if (scan(format(at:at), '0123456789') == 0) exit
         if (at - start >= 3_I4P) then
            number = -1_I4P
         elseif (number >= 0_I4P) then
            number = number * 10_I4P + (iachar(format(at:at)) - iachar('0'))
         endif
         at = at + 1_I4P
      enddo
      endsubroutine digits_at
   endsubroutine sprintf_value

   pure function count_words(text) result(n)
   !< Number of blank-separated words of `text`.
   character(len=*), intent(in) :: text !< Text.
   integer(I4P)                 :: n    !< Words.
   integer(I4P)                 :: i    !< Character counter.
   logical                      :: in_word !< Inside a word.

   n = 0_I4P
   in_word = .false.
   do i = 1_I4P, len(text, kind=I4P)
      if (is_blank(text(i:i))) then
         in_word = .false.
      elseif (.not. in_word) then
         in_word = .true.
         n = n + 1_I4P
      endif
   enddo
   endfunction count_words

   pure function nth_word(text, k) result(w)
   !< Word `k` (from 1) of `text`, empty if none.
   character(len=*), intent(in)  :: text !< Text.
   integer(I8P),     intent(in)  :: k    !< Word number.
   character(len=:), allocatable :: w    !< Word.
   integer(I4P)                  :: i    !< Character counter.
   integer(I4P)                  :: start !< Word start.
   integer(I8P)                  :: n    !< Words seen.

   w = ''
   n = 0_I8P
   i = 1_I4P
   do while (i <= len(text, kind=I4P))
      if (is_blank(text(i:i))) then
         i = i + 1_I4P
         cycle
      endif
      start = i
      do while (i <= len(text, kind=I4P))
         if (is_blank(text(i:i))) exit
         i = i + 1_I4P
      enddo
      n = n + 1_I8P
      if (n == k) then
         w = text(start:i - 1_I4P)
         return
      endif
   enddo
   endfunction nth_word

   pure function trim_blanks(text) result(t)
   !< `text` without leading and trailing blanks (spaces, tabs, new lines).
   character(len=*), intent(in)  :: text  !< Text.
   character(len=:), allocatable :: t     !< Trimmed text.
   integer(I4P)                  :: first !< First kept.
   integer(I4P)                  :: last  !< Last kept.

   first = 1_I4P
   last = len(text, kind=I4P)
   do while (first <= last)
      if (.not. is_blank(text(first:first))) exit
      first = first + 1_I4P
   enddo
   do while (last >= first)
      if (.not. is_blank(text(last:last))) exit
      last = last - 1_I4P
   enddo
   t = text(first:last)
   endfunction trim_blanks

   elemental function is_blank(c) result(yes)
   !< Whether `c` is a space, a tab or a new line.
   character(len=1), intent(in) :: c   !< Character.
   logical                      :: yes !< Blank.

   yes = c == ' ' .or. c == achar(9) .or. c == achar(10) .or. c == achar(13)
   endfunction is_blank

   pure function to_lower(c) result(l)
   !< Lower case of an ASCII letter.
   character(len=1), intent(in) :: c !< Character.
   character(len=1)             :: l !< Lower case.

   l = c
   if (c >= 'A' .and. c <= 'Z') l = achar(iachar(c) + 32)
   endfunction to_lower

   pure subroutine index_of(v, i, ok)
   !< `v` as an array index (a real truncated, a string's leading number): false if it is not a number.
   type(value_object), intent(in)  :: v  !< Value.
   integer(I8P),       intent(out) :: i  !< Index.
   logical,            intent(out) :: ok !< A number.
   type(value_object)              :: n  !< Its number.
   integer(I4P)                    :: err !< Type error.

   i = 0_I8P
   n = v
   ok = .true.
   if (n%is_string) call numeric(n, ok, err)
   if (.not. ok) return
   if (n%is_int) then
      i = n%i
   elseif (ieee_is_nan(n%r) .or. abs(n%r) >= INT_LIMIT) then
      ok = .false.
   else
      i = int(n%r, I8P)
   endif
   endsubroutine index_of

   pure function list_text(list) result(text)
   !< Elements as gnuplot's `print` shows an array: `[1,2.5,"x",]` (strings quoted, an element without a value empty).
   type(value_list), intent(in)  :: list !< Elements.
   character(len=:), allocatable :: text !< Text.
   integer(I4P)                  :: j    !< Element counter.

   text = '['
   do j = 1_I4P, size(list%items, kind=I4P)
      if (j > 1_I4P) text = text//','
      if (.not. list%set(j)) cycle
      if (list%items(j)%is_string) then
         text = text//'"'//list%items(j)%s//'"'
      else
         text = text//number_text(list%items(j))
      endif
   enddo
   text = text//']'
   endfunction list_text

   pure function slice_list(list, first, last) result(piece)
   !< Elements `first` to `last` of `list`, clamped to it (gnuplot's A[0:9]), none if `first` > `last`.
   type(value_list), intent(in) :: list  !< Elements.
   integer(I8P),     intent(in) :: first !< First index.
   integer(I8P),     intent(in) :: last  !< Last index.
   type(value_list)             :: piece !< The slice.
   integer(I8P)                 :: a     !< First index kept.
   integer(I8P)                 :: b     !< Last index kept.

   a = max(1_I8P, first)
   b = min(size(list%items, kind=I8P), last)
   if (a > b) then
      allocate(piece%items(0), piece%set(0))
   else
      piece%items = list%items(a:b)
      piece%set = list%set(a:b)
   endif
   endfunction slice_list

   pure function lines_list(text) result(list)
   !< The lines of a datablock `text` (each ended by a newline) as string elements.
   character(len=*), intent(in) :: text !< Datablock text.
   type(value_list)             :: list !< Lines.
   integer(I4P)                 :: n    !< Lines.
   integer(I4P)                 :: k    !< Character counter.
   integer(I4P)                 :: first !< Current line start.

   n = 0_I4P
   do k = 1_I4P, len(text, kind=I4P)
      if (text(k:k) == new_line('a')) n = n + 1_I4P
   enddo
   allocate(list%items(n), list%set(n))
   list%set = .true.
   n = 0_I4P
   first = 1_I4P
   do k = 1_I4P, len(text, kind=I4P)
      if (text(k:k) /= new_line('a')) cycle
      n = n + 1_I4P
      list%items(n) = string_value(text(first:k - 1_I4P))
      first = k + 1_I4P
   enddo
   endfunction lines_list

   pure subroutine push_list(list, item)
   !< Append `item` to `list` (an unallocated `list` is empty), through a temporary: see `push`.
   type(value_list), allocatable, intent(inout) :: list(:)  !< List.
   type(value_list),              intent(in)    :: item     !< New item.
   type(value_list), allocatable                :: grown(:) !< List, one more.
   integer(I4P)                                 :: n        !< Items before the push.

   n = 0_I4P
   if (allocated(list)) n = size(list, kind=I4P)
   allocate(grown(n + 1_I4P))
   if (n > 0_I4P) grown(1_I4P:n) = list
   grown(n + 1_I4P) = item
   call move_alloc(grown, list)
   endsubroutine push_list

   pure function any_name(list, name) result(yes)
   !< Whether `list` holds `name`.
   type(name_object), intent(in) :: list(:) !< List.
   character(len=*),  intent(in) :: name    !< Name.
   logical                       :: yes     !< Found.
   integer(I4P)                  :: k       !< Counter.

   yes = .false.
   do k = 1_I4P, size(list, kind=I4P)
      if (list(k)%text == name) yes = .true.
   enddo
   endfunction any_name

   pure subroutine push_value(list, item)
   !< Append `item` to `list` (an unallocated `list` is empty), through a temporary: see `push`.
   type(value_object), allocatable, intent(inout) :: list(:)  !< List.
   type(value_object),              intent(in)    :: item     !< New item.
   type(value_object), allocatable                :: grown(:) !< List, one more.
   integer(I4P)                                   :: n        !< Items before the push.

   n = 0_I4P
   if (allocated(list)) n = size(list, kind=I4P)
   allocate(grown(n + 1_I4P))
   if (n > 0_I4P) grown(1_I4P:n) = list
   grown(n + 1_I4P) = item
   call move_alloc(grown, list)
   endsubroutine push_value

   pure subroutine push_name(list, item)
   !< Append `item` to `list` (an unallocated `list` is empty), through a temporary: see `push`.
   type(name_object), allocatable, intent(inout) :: list(:)  !< List.
   type(name_object),              intent(in)    :: item     !< New item.
   type(name_object), allocatable                :: grown(:) !< List, one more.
   integer(I4P)                                  :: n        !< Items before the push.

   n = 0_I4P
   if (allocated(list)) n = size(list, kind=I4P)
   allocate(grown(n + 1_I4P))
   if (n > 0_I4P) grown(1_I4P:n) = list
   grown(n + 1_I4P) = item
   call move_alloc(grown, list)
   endsubroutine push_name

endmodule foresight_expression_ops
