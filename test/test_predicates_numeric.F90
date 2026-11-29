program test_predicates_numeric
  use iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, &
#ifdef FORTRAN_STRING_HAS_REAL128
                             r4 => real32, r8 => real64, r16 => real128
#else
                             r4 => real32, r8 => real64
#endif
  use string, only: string_t
  use test_runner, only: test_suite_t
  implicit none

  type(test_suite_t) :: t
  type(string_t)     :: s, uninit
  type(string_t)     :: nums(3)
  integer(i1)        :: v1
  integer(i2)        :: v2
  integer(i4)        :: v4, arr_i4(3)
  integer(i8)        :: v8
  real(r4)           :: f4
  real(r8)           :: f8
  complex(r4)        :: c4
  complex(r8)        :: c8
#ifdef FORTRAN_STRING_HAS_REAL128
  real(r16)          :: f16
  complex(r16)       :: c16
#endif
  logical            :: b
  integer            :: stat

  call t%init('PredicatesAndNumeric')

  !--- Predicates ---
  call t%assert_true(uninit%is_empty(), 'uninit is_empty', __FILE__, __LINE__)
  s = '';  call t%assert_true(s%is_empty(), 'empty is_empty', __FILE__, __LINE__)
  s = ' '; call t%assert_false(s%is_empty(), 'space not empty', __FILE__, __LINE__)

  call t%assert_true(uninit%is_blank(), 'uninit is_blank', __FILE__, __LINE__)
  s = ' ' // achar(9) // achar(10)
  call t%assert_true(s%is_blank(), 'ws is_blank', __FILE__, __LINE__)
  s = ' a '; call t%assert_false(s%is_blank(), 'non-ws not blank', __FILE__, __LINE__)

  s = '0123456789'; call t%assert_true(s%is_digit(), 'digits', __FILE__, __LINE__)
  s = '-123';       call t%assert_false(s%is_digit(), 'sign not digit', __FILE__, __LINE__)
  s = '';           call t%assert_false(s%is_digit(), 'empty not digit', __FILE__, __LINE__)

  s = 'HelloWorld'; call t%assert_true(s%is_alpha(), 'alpha', __FILE__, __LINE__)
  s = 'Hello1';     call t%assert_false(s%is_alpha(), 'alnum not alpha', __FILE__, __LINE__)
  s = 'Hello123';   call t%assert_true(s%is_alnum(), 'alnum', __FILE__, __LINE__)
  s = 'Hello_123';  call t%assert_false(s%is_alnum(), 'underscore not alnum', __FILE__, __LINE__)

  s = 'abc123!'; call t%assert_true(s%is_lower(), 'lower with non-cased', __FILE__, __LINE__)
  s = '123!';    call t%assert_false(s%is_lower(), 'no cased chars not lower', __FILE__, __LINE__)
  s = 'abC';     call t%assert_false(s%is_lower(), 'mixed not lower', __FILE__, __LINE__)

  s = 'ABC123!'; call t%assert_true(s%is_upper(), 'upper with non-cased', __FILE__, __LINE__)
  s = '123!';    call t%assert_false(s%is_upper(), 'no cased chars not upper', __FILE__, __LINE__)
  s = 'ABc';     call t%assert_false(s%is_upper(), 'mixed not upper', __FILE__, __LINE__)

  !--- Convenience functions with defaults ---
  s = '  -42  ';       call t%assert_eq_int(s%to_int(), -42_i4, __FILE__, __LINE__)
  s = 'invalid';       call t%assert_eq_int(s%to_int(default=-1), -1_i4, __FILE__, __LINE__)
  s = '123abc';        call t%assert_eq_int(s%to_int(default=-9), -9_i4, __FILE__, __LINE__)
  s = '9000000000000'; call t%assert_eq_int64(s%to_int64(), 9000000000000_i8, __FILE__, __LINE__)
  s = '3.25';          call t%assert_near_r4(s%to_real(), 3.25_r4, 1.0e-6_r4, __FILE__, __LINE__)
  s = '  -1.5e-3 ';    call t%assert_near_r8(s%to_real64(), -1.5e-3_r8, 1.0e-12_r8, __FILE__, __LINE__)
  s = '1.5abc';        call t%assert_near_r8(s%to_real64(default=-99.0_r8), -99.0_r8, 1.0e-12_r8, __FILE__, __LINE__)

  s = 'True';     call t%assert_true(s%to_logical(), 'True', __FILE__, __LINE__)
  s = ' .TRUE. '; call t%assert_true(s%to_logical(), '.TRUE.', __FILE__, __LINE__)
  s = '1';        call t%assert_true(s%to_logical(), '1', __FILE__, __LINE__)
  s = 'false';    call t%assert_false(s%to_logical(), 'false', __FILE__, __LINE__)
  s = '0';        call t%assert_false(s%to_logical(), '0', __FILE__, __LINE__)
  s = 'maybe';    call t%assert_true(s%to_logical(default=.true.), 'invalid logical default', __FILE__, __LINE__)

  !--- Generic to_number(val, stat) for all kinds ---
  s = '-120'
  call s%to_number(v1, stat)
  call t%assert_eq_int(stat, 0, __FILE__, __LINE__)
  call t%assert_eq_int(int(v1, i4), -120, __FILE__, __LINE__)

  s = '999' ! overflows int8
  call s%to_number(v1, stat)
  call t%assert_true(stat /= 0, 'int8 overflow rejected', __FILE__, __LINE__)

  s = '32000'
  call s%to_number(v2, stat)
  call t%assert_eq_int(stat, 0, __FILE__, __LINE__)
  call t%assert_eq_int(int(v2, i4), 32000, __FILE__, __LINE__)

  s = '+123456'
  call s%to_number(v4, stat)
  call t%assert_eq_int(stat, 0, __FILE__, __LINE__)
  call t%assert_eq_int(v4, 123456_i4, __FILE__, __LINE__)

  s = '123 456' ! trailing junk rejected
  call s%to_number(v4, stat)
  call t%assert_true(stat /= 0, 'int32 trailing junk rejected', __FILE__, __LINE__)

  s = '-9223372036854775807'
  call s%to_number(v8, stat)
  call t%assert_eq_int(stat, 0, __FILE__, __LINE__)
  call t%assert_eq_int64(v8, -9223372036854775807_i8, __FILE__, __LINE__)

  s = '2.5e2'
  call s%to_number(f4, stat)
  call t%assert_eq_int(stat, 0, __FILE__, __LINE__)
  call t%assert_near_r4(f4, 250.0_r4, 1.0e-5_r4, __FILE__, __LINE__)

  s = '1.23456789012345'
  call s%to_number(f8, stat)
  call t%assert_eq_int(stat, 0, __FILE__, __LINE__)
  call t%assert_near_r8(f8, 1.23456789012345_r8, 1.0e-14_r8, __FILE__, __LINE__)

  s = '1.5/' ! slash must be rejected
  call s%to_number(f8, stat)
  call t%assert_true(stat /= 0, 'real slash rejected', __FILE__, __LINE__)

#ifdef FORTRAN_STRING_HAS_REAL128
  s = '3.14159265358979323846264338'
  call s%to_number(f16, stat)
  call t%assert_eq_int(stat, 0, __FILE__, __LINE__)
  call t%assert_near_r16(f16, 3.14159265358979323846264338_r16, 1.0e-24_r16, __FILE__, __LINE__)
#endif

  ! Complex parsing
  s = '(1.5, -2.25)'
  call s%to_number(c4, stat)
  call t%assert_eq_int(stat, 0, __FILE__, __LINE__)
  call t%assert_near_r4(real(c4, r4), 1.5_r4, 1.0e-6_r4, __FILE__, __LINE__)
  call t%assert_near_r4(aimag(c4), -2.25_r4, 1.0e-6_r4, __FILE__, __LINE__)

  s = '(3.5,4.25)'
  call s%to_number(c8, stat)
  call t%assert_eq_int(stat, 0, __FILE__, __LINE__)
  call t%assert_near_r8(real(c8, r8), 3.5_r8, 1.0e-12_r8, __FILE__, __LINE__)
  call t%assert_near_r8(aimag(c8), 4.25_r8, 1.0e-12_r8, __FILE__, __LINE__)

#ifdef FORTRAN_STRING_HAS_REAL128
  s = '(1.25,-0.5)'
  call s%to_number(c16, stat)
  call t%assert_eq_int(stat, 0, __FILE__, __LINE__)
  call t%assert_near_r16(real(c16, r16), 1.25_r16, 1.0e-24_r16, __FILE__, __LINE__)
  call t%assert_near_r16(aimag(c16), -0.5_r16, 1.0e-24_r16, __FILE__, __LINE__)
#endif

  s = 'not_a_complex'
  call s%to_number(c8, stat)
  call t%assert_true(stat /= 0, 'invalid complex rejected', __FILE__, __LINE__)

  ! Logical parsing
  s = 'F'
  call s%to_number(b, stat)
  call t%assert_eq_int(stat, 0, __FILE__, __LINE__)
  call t%assert_false(b, 'F parsed as false', __FILE__, __LINE__)

  ! Elemental array parsing
  nums = [string_t('10'), string_t('20'), string_t('30')]
  arr_i4 = nums%to_int()
  call t%assert_true(all(arr_i4 == [10, 20, 30]), 'elemental to_int', __FILE__, __LINE__)

  call t%finish()
end program test_predicates_numeric
