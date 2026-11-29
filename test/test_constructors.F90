program test_constructors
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
  type(string_t)     :: arr(3)
  integer(i1)        :: v1
  integer(i2)        :: v2
  integer(i4)        :: v4
  integer(i8)        :: v8
  real(r8)           :: parsed_r8
  integer            :: stat

  call t%init('Constructors')

  ! Uninitialized string_t behaves transparently as empty string
  call t%assert_eq_int(uninit%len(), 0, __FILE__, __LINE__)
  call t%assert_eq_int(uninit%len_trim(), 0, __FILE__, __LINE__)
  call t%assert_eq_char(uninit%char(), '', __FILE__, __LINE__)
  call t%assert_eq_char(uninit%value(), '', __FILE__, __LINE__)
  call t%assert_true(uninit == '', 'uninit == ""', __FILE__, __LINE__)

  ! Character constructor preserves trailing spaces
  s = string_t('abc ')
  call t%assert_eq_str(s, 'abc ', __FILE__, __LINE__)
  call t%assert_eq_int(s%len(), 4, __FILE__, __LINE__)
  call t%assert_eq_int(s%len_trim(), 3, __FILE__, __LINE__)

  s = string_t('')
  call t%assert_eq_int(s%len(), 0, __FILE__, __LINE__)

  ! Integer constructors (all kinds, including min/max extremes & custom fmt)
  v1 = -huge(0_i1) - 1_i1
  call t%assert_eq_str(string_t(v1), '-128', __FILE__, __LINE__)
  call t%assert_eq_str(string_t(huge(0_i1)), '127', __FILE__, __LINE__)

  v2 = -huge(0_i2) - 1_i2
  call t%assert_eq_str(string_t(v2), '-32768', __FILE__, __LINE__)
  call t%assert_eq_str(string_t(huge(0_i2)), '32767', __FILE__, __LINE__)

  v4 = -huge(0_i4) - 1_i4
  call t%assert_eq_str(string_t(v4), '-2147483648', __FILE__, __LINE__)
  call t%assert_eq_str(string_t(123_i4), '123', __FILE__, __LINE__)
  call t%assert_eq_str(string_t(42_i4, fmt='i0.5'), '00042', __FILE__, __LINE__)
  call t%assert_eq_str(string_t(42_i4, fmt='(i5)'), '   42', __FILE__, __LINE__)

  v8 = -huge(0_i8) - 1_i8
  call t%assert_eq_str(string_t(v8), '-9223372036854775808', __FILE__, __LINE__)
  call t%assert_eq_str(string_t(huge(0_i8)), '9223372036854775807', __FILE__, __LINE__)

  ! Logical constructor
  call t%assert_eq_str(string_t(.true.), 'True', __FILE__, __LINE__)
  call t%assert_eq_str(string_t(.false.), 'False', __FILE__, __LINE__)

  ! Real32 / Real64 / Real128 constructors
  ! High decimal_width (>= 10) and large width (>= 100) must NEVER overflow!
  s = string_t(3.141592653589793_r8, decimal_width=12)
  call s%to_number(parsed_r8, stat)
  call t%assert_eq_int(stat, 0, __FILE__, __LINE__)
  call t%assert_near_r8(parsed_r8, 3.141592653589793_r8, 1.0e-10_r8, __FILE__, __LINE__)

  s = string_t(1.23_r4, decimal_width=3, width=120)
  call t%assert_eq_int(s%len(), 120, __FILE__, __LINE__)
  call t%assert_true(s%ends_with('1.23'), 'width=120 ends with 1.23', __FILE__, __LINE__)

  ! Width-only (without decimal_width) must be respected
  s = string_t(1.5_r4, width=10)
  call t%assert_eq_int(s%len(), 10, __FILE__, __LINE__)
  s = s%strip()
  call t%assert_true(s%starts_with('1.5'), 'width-only real', __FILE__, __LINE__)

  ! Custom fmt (positional and keyword, with and without parentheses)
  call t%assert_eq_str(string_t(3.14159_r8, 'f0.2'), '3.14', __FILE__, __LINE__)
  call t%assert_eq_str(string_t(3.14159_r8, fmt='f0.2'), '3.14', __FILE__, __LINE__)
  call t%assert_eq_str(string_t(-3.14159_r8, fmt='(f8.2)'), '   -3.14', __FILE__, __LINE__)
  call t%assert_eq_str(string_t(12.345_r4, fmt='f0.1'), '12.3', __FILE__, __LINE__)

  ! Default G0 output round-trips accurately for r4, r8, r16
  s = string_t(0.0123456789_r8)
  call s%to_number(parsed_r8, stat)
  call t%assert_eq_int(stat, 0, __FILE__, __LINE__)
  call t%assert_near_r8(parsed_r8, 0.0123456789_r8, 1.0e-15_r8, __FILE__, __LINE__)

#ifdef FORTRAN_STRING_HAS_REAL128
  s = string_t(1.2345678901234567890123456789_r16, fmt='f0.20')
  call t%assert_true(s%starts_with('1.234567890123456789'), 'real128 precision', __FILE__, __LINE__)
#endif

  ! Complex constructors (r4, r8, r16)
  s = string_t((1.5_r4, -2.25_r4), fmt='f0.2')
  call t%assert_eq_str(s, '(1.50,-2.25)', __FILE__, __LINE__)

  s = string_t((3.0_r8, 4.0_r8), fmt='f0.1', width=12)
  call t%assert_eq_str(s, '   (3.0,4.0)', __FILE__, __LINE__)

#ifdef FORTRAN_STRING_HAS_REAL128
  s = string_t((1.25_r16, 2.5_r16), fmt='f0.2')
  call t%assert_eq_str(s, '(1.25,2.50)', __FILE__, __LINE__)
#endif

  ! Elemental array construction
  arr = string_t([1, 20, 300])
  call t%assert_eq_str(arr(1), '1', __FILE__, __LINE__)
  call t%assert_eq_str(arr(2), '20', __FILE__, __LINE__)
  call t%assert_eq_str(arr(3), '300', __FILE__, __LINE__)

  call t%finish()
end program test_constructors
