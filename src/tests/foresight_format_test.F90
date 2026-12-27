!< foresight_format test: exact decimal strings, XML escaping, tick formats (checked against C printf).
program foresight_format_test
!< foresight_format test: exact decimal strings, XML escaping, tick formats (checked against C printf).
use, intrinsic :: iso_fortran_env, only : output_unit
use foresight_format, only : decimal_of, decimal_str, fixed, format_check, format_decimal, int_str, parse_decimal, &
                             real_str, xml_escape
use penf, only : I4P, I8P, R8P

implicit none
logical                       :: test_passed(29) !< Per-check outcome.
character(len=:), allocatable :: label           !< Formatted label.
character(len=:), allocatable :: sup             !< Formatted superscript.
integer(I8P)                  :: n               !< Decimal mantissa.
integer(I4P)                  :: e               !< Decimal exponent.
logical                       :: ok              !< Parsed.

test_passed( 1) = int_str(-42_I8P) == '-42'
test_passed( 2) = decimal_str(15_I8P, 1_I4P) == '1.5'
test_passed( 3) = decimal_str(-5_I8P, 3_I4P) == '-0.005'
test_passed( 4) = decimal_str(15_I8P, -2_I4P) == '1500'
test_passed( 5) = decimal_str(100_I8P, 2_I4P) == '1'
test_passed( 6) = fixed(0.5_R8P, 2_I4P) == '0.5'
test_passed( 7) = fixed(-0.001_R8P, 2_I4P) == '0'
test_passed( 8) = fixed(123.456789_R8P, 6_I4P) == '123.456789'
test_passed( 9) = fixed(1.0e30_R8P, 2_I4P) == '100000000000'
test_passed(10) = xml_escape('a<b & "c">') == 'a&lt;b &amp; &quot;c&quot;&gt;'
! the control characters XML 1.0 forbids are dropped, tab and carriage return kept (gnuplot's charset.dem)
test_passed(29) = xml_escape('a'//achar(1)//achar(27)//'b'//achar(9)//'c'//achar(13)//achar(31)) == &
                  'ab'//achar(9)//'c'//achar(13)
test_passed(11) = real_str(1.0_R8P) == '1e0'
test_passed(12) = real_str(-1.23e-4_R8P) == '-1.23e-4'
test_passed(13) = real_str(6.02214076e23_R8P) == '6.02214076e23'

! exact decimals
call parse_decimal('-0.2500', n, e, ok)
test_passed(14) = ok .and. n == -25_I8P .and. e == -2_I4P
call parse_decimal('1.5e3', n, e, ok)
test_passed(15) = ok .and. n == 15_I8P .and. e == 2_I4P
call parse_decimal('1.2.3', n, e, ok)
test_passed(16) = .not. ok
call decimal_of(0.1_R8P, n, e)
test_passed(17) = n == 1_I8P .and. e == -1_I4P

! tick formats, as C printf on the exact value: rounding half to even, carries, flags, width, %%
test_passed(18) = label_of('%.2f', 125_I8P, -3_I4P) == '0.12'
test_passed(19) = label_of('%.0f', 25_I8P, -1_I4P) == '2' .and. label_of('%.0f', 35_I8P, -1_I4P) == '4'
test_passed(20) = label_of('%.1e', 99999_I8P, -4_I4P) == '1.0e+01'
test_passed(21) = label_of('%g', 1_I8P, 6_I4P) == '1e+06' .and. label_of('%g', 12345_I8P, -2_I4P) == '123.45'
test_passed(22) = label_of('%+08.3f', -15_I8P, -1_I4P) == '-001.500'
test_passed(23) = label_of('t=%.1fs %%', 3_I8P, 0_I4P) == 't=3.0s %'
call format_decimal('%h', 15_I8P, 5_I4P, label, sup)
test_passed(24) = label == '1.5x10' .and. sup == '6'
test_passed(25) = label_of('%-6.1f|', 5_I8P, -1_I4P) == '0.5   |'
test_passed(26) = len(format_check('%.3g')) == 0 .and. index(format_check('%d'), 'unsupported conversion') > 0
! several conversions of the same value, as gnuplot; a conversion it does not know
! a format without a conversion is its text, as gnuplot
test_passed(27) = label_of('%.0f %.1e', 25_I8P, -1_I4P) == '2 2.5e+00' .and. len(format_check('abc')) == 0 .and. &
                  label_of('abc', 25_I8P, -1_I4P) == 'abc' .and. index(format_check('%y'), 'unsupported conversion') > 0
! gnuplot 6.0's mantissas, powers and prefixes (its gprintf output, base 10 as for the tick labels); on a decimal tie
! (12.5, 255, 3.45 to one decimal) the mantissa is libm's pow: glibc (gfortran, gnuplot) rounds it one way, nvfortran's
! own library the other, so either label is right there
test_passed(28) = same('%t', 996_I8P, -2_I4P, '0.996000') .and. &
                  same('%T', 94_I8P, -1_I4P, '0') .and. &
                  either('%T', 95_I8P, -1_I4P, '0', '1') .and. &
                  same('%T', 96_I8P, -1_I4P, '1') .and. &
                  either('%.1t*10^{%T}', 125_I8P, -1_I4P, '1.3*10^{1}', '1.2*10^{1}') .and. &
                  either('%.1t*10^{%T}', 255_I8P, 0_I4P, '2.5*10^{2}', '2.6*10^{2}') .and. &
                  same('%S', -345_I8P, -5_I4P, '-3') .and. &
                  same('%.1s%c', 12345_I8P, -1_I4P, '1.2k') .and. &
                  same('%.1s%c', 602_I8P, 21_I4P, '602.0Z') .and. &
                  same('%c', 3_I8P, -30_I4P, 'e-30') .and. &
                  same('%3.0s %cm', 1_I8P, -3_I4P, '  1 mm') .and. &
                  same('%B', 1536_I8P, 0_I4P, 'ki') .and. &
                  same('%.2b%B', 1048576_I8P, 0_I4P, '1.00Mi') .and. &
                  same('%.3P', 314159265358979_I8P, -14_I4P, '1.000') .and. &
                  same('%x', -1_I8P, 0_I4P, 'ffffffffffffffff') .and. &
                  same('%X', 255_I8P, 0_I4P, 'FF') .and. &
                  same('%o', 255_I8P, 0_I4P, '377') .and. &
                  either('%05.1t', -345_I8P, -5_I4P, '-03.4', '-03.5')

write(output_unit, '(A,28L2)') 'foresight_format checks:', test_passed
write(output_unit, '(A,L1)') 'Are all tests passed? ', all(test_passed)
if (.not. all(test_passed)) error stop 1

contains
   function same(format, n, e, expected) result(equal)
   !< Whether `format` labels `n * 10**e` as `expected`, reporting a difference.
   character(len=*), intent(in) :: format   !< Format.
   integer(I8P),     intent(in) :: n        !< Mantissa.
   integer(I4P),     intent(in) :: e        !< Exponent.
   character(len=*), intent(in) :: expected !< Label.
   logical                      :: equal    !< Same label.
   character(len=:), allocatable :: got     !< Label made.

   got = label_of(format, n, e)
   equal = got == expected
   if (.not. equal) write(output_unit, '(A)') format//': "'//got//'", expected "'//expected//'"'
   endfunction same

   function either(format, n, e, expected, other) result(equal)
   !< Whether `format` labels `n * 10**e` as `expected` or as `other` (a tie of libm's rounding), reporting a difference.
   character(len=*), intent(in)  :: format   !< Format.
   integer(I8P),     intent(in)  :: n        !< Mantissa.
   integer(I4P),     intent(in)  :: e        !< Exponent.
   character(len=*), intent(in)  :: expected !< Label (glibc).
   character(len=*), intent(in)  :: other    !< Label (another libm).
   logical                       :: equal    !< One of them.
   character(len=:), allocatable :: got      !< Label made.

   got = label_of(format, n, e)
   equal = got == expected .or. got == other
   if (.not. equal) write(output_unit, '(A)') format//': "'//got//'", expected "'//expected//'"'
   endfunction either

   function label_of(format, n, e) result(label)
   !< Label of `n * 10**e` by `format`.
   character(len=*), intent(in)  :: format !< Format.
   integer(I8P),     intent(in)  :: n      !< Mantissa.
   integer(I4P),     intent(in)  :: e      !< Exponent.
   character(len=:), allocatable :: label  !< Label.
   character(len=:), allocatable :: sup    !< Superscript.

   call format_decimal(format, n, e, label, sup)
   endfunction label_of
endprogram foresight_format_test
