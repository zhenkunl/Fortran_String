program test_operators
  use string, only: string_t
  use test_runner, only: test_suite_t
  implicit none

  type(test_suite_t)            :: t
  type(string_t)                :: s1, s2, s3, uninit
  type(string_t)                :: a(3), b(3), c(3)
  character(len=:), allocatable :: raw_ch

  call t%init('Operators')

  ! Assignment (including unallocated rhs and allocatable char lhs)
  s1 = uninit
  call t%assert_eq_str(s1, '', __FILE__, __LINE__)
  call t%assert_eq_int(s1%len(), 0, __FILE__, __LINE__)

  s1 = 'hello'
  raw_ch = s1
  call t%assert_eq_char(raw_ch, 'hello', __FILE__, __LINE__)

  raw_ch = uninit
  call t%assert_eq_char(raw_ch, '', __FILE__, __LINE__)

  ! Concatenation with string_t, character, and unallocated
  s1 = '123'
  s2 = '456'
  s3 = s1 // s2
  call t%assert_eq_str(s3, '123456', __FILE__, __LINE__)
  call t%assert_eq_str(s1 // '456', '123456', __FILE__, __LINE__)
  call t%assert_eq_str('123' // s2, '123456', __FILE__, __LINE__)
  call t%assert_eq_str(uninit // 'abc', 'abc', __FILE__, __LINE__)
  call t%assert_eq_str('abc' // uninit, 'abc', __FILE__, __LINE__)
  call t%assert_eq_str(uninit // uninit, '', __FILE__, __LINE__)

  ! Strict length-sensitive comparisons (trailing spaces matter!)
  s1 = '123'
  s2 = '123 '
  call t%assert_false(s1 == s2, '123 == "123 " must be false', __FILE__, __LINE__)
  call t%assert_true(s1 /= s2, '123 /= "123 " must be true', __FILE__, __LINE__)
  call t%assert_true(s1 < s2, '123 < "123 " must be true', __FILE__, __LINE__)
  call t%assert_true(s1 <= s2, '123 <= "123 " must be true', __FILE__, __LINE__)
  call t%assert_true(s2 > s1, '"123 " > 123 must be true', __FILE__, __LINE__)
  call t%assert_true(s2 >= s1, '"123 " >= 123 must be true', __FILE__, __LINE__)

  ! Empty vs space vs uninitialized
  call t%assert_true(uninit == '', 'uninit == ""', __FILE__, __LINE__)
  call t%assert_true('' == uninit, '"" == uninit', __FILE__, __LINE__)
  call t%assert_false(uninit == ' ', 'uninit /= " "', __FILE__, __LINE__)
  call t%assert_true(uninit < ' ', 'uninit < " "', __FILE__, __LINE__)

  ! Mixed string_t and character comparisons
  s1 = '789'
  call t%assert_true(s1 == '789', 's == char', __FILE__, __LINE__)
  call t%assert_true('789' == s1, 'char == s', __FILE__, __LINE__)
  call t%assert_true(s1 /= '789 ', 's /= char with space', __FILE__, __LINE__)
  call t%assert_true('789 ' /= s1, 'char with space /= s', __FILE__, __LINE__)
  call t%assert_true(s1 > '788', 's > char', __FILE__, __LINE__)
  call t%assert_true('788' < s1, 'char < s', __FILE__, __LINE__)
  call t%assert_true(s1 < '790', 's < char', __FILE__, __LINE__)
  call t%assert_true('790' > s1, 'char > s', __FILE__, __LINE__)
  call t%assert_true(s1 >= '789', 's >= char', __FILE__, __LINE__)
  call t%assert_true('789' <= s1, 'char <= s', __FILE__, __LINE__)
  call t%assert_true(s1 <= '789', 's <= char', __FILE__, __LINE__)
  call t%assert_true('789' >= s1, 'char >= s', __FILE__, __LINE__)

  ! Elemental array operators
  a = [string_t('a'), string_t('b'), string_t('c')]
  b = [string_t('1'), string_t('2'), string_t('3')]
  c = a // '-' // b
  call t%assert_true(all(c == [string_t('a-1'), string_t('b-2'), string_t('c-3')]), &
                     'elemental concat and eq', __FILE__, __LINE__)
  call t%assert_true(all(a < b .eqv. [.false., .false., .false.]), 'elemental lt', __FILE__, __LINE__)

  call t%finish()
end program test_operators
