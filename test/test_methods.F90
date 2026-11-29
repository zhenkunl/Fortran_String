program test_methods
  use string, only: string_t
  use test_runner, only: test_suite_t
  implicit none

  type(test_suite_t)          :: t
  type(string_t)              :: s, tmp, empty, uninit, sep
  type(string_t)              :: arr(2)
  type(string_t), allocatable :: parts(:)

  call t%init('Methods')

  empty = ''

  ! Case & reverse (including empty and uninitialized)
  s = 'aBcD'
  call t%assert_eq_str(s%reverse(), 'DcBa', __FILE__, __LINE__)
  call t%assert_eq_str(s%to_lower(), 'abcd', __FILE__, __LINE__)
  call t%assert_eq_str(s%to_upper(), 'ABCD', __FILE__, __LINE__)
  call t%assert_eq_str(s%capitalize(), 'Abcd', __FILE__, __LINE__)
  call t%assert_eq_str(empty%capitalize(), '', __FILE__, __LINE__)
  call t%assert_eq_str(uninit%capitalize(), '', __FILE__, __LINE__)
  call t%assert_eq_str(uninit%reverse(), '', __FILE__, __LINE__)

  ! Trim / adjustl / adjustr / strip / lstrip / rstrip
  s = '  hello  '
  call t%assert_eq_str(s%trim(), '  hello', __FILE__, __LINE__)
  call t%assert_eq_str(s%adjustl(), 'hello    ', __FILE__, __LINE__)
  call t%assert_eq_str(s%adjustr(), '    hello', __FILE__, __LINE__)
  call t%assert_eq_str(s%strip(), 'hello', __FILE__, __LINE__)
  call t%assert_eq_str(s%lstrip(), 'hello  ', __FILE__, __LINE__)
  call t%assert_eq_str(s%rstrip(), '  hello', __FILE__, __LINE__)

  s = achar(9) // '  hi ' // achar(10) // achar(13)
  call t%assert_eq_str(s%strip(), 'hi', __FILE__, __LINE__)

  s = 'xxxyhelloyxx'
  call t%assert_eq_str(s%strip('xy'), 'hello', __FILE__, __LINE__)
  call t%assert_eq_str(s%lstrip(string_t('xy')), 'helloyxx', __FILE__, __LINE__)
  call t%assert_eq_str(s%rstrip(string_t('xy')), 'xxxyhello', __FILE__, __LINE__)
  tmp = 'xxxx'
  call t%assert_eq_str(tmp%strip('x'), '', __FILE__, __LINE__)
  call t%assert_eq_str(uninit%strip(), '', __FILE__, __LINE__)

  ! Alignment: ljust / rjust / center
  s = 'hi'
  call t%assert_eq_str(s%ljust(5), 'hi   ', __FILE__, __LINE__)
  call t%assert_eq_str(s%ljust(5, '.'), 'hi...', __FILE__, __LINE__)
  call t%assert_eq_str(s%rjust(5, '0'), '000hi', __FILE__, __LINE__)
  call t%assert_eq_str(s%center(6, '*'), '**hi**', __FILE__, __LINE__)
  call t%assert_eq_str(s%center(5, '*'), '*hi**', __FILE__, __LINE__)
  call t%assert_eq_str(s%center(1, '*'), 'hi', __FILE__, __LINE__)

  ! Repeat (including 0 and negative counts)
  s = 'abc'
  call t%assert_eq_str(s%repeat(3), 'abcabcabc', __FILE__, __LINE__)
  call t%assert_eq_str(s%repeat(0), '', __FILE__, __LINE__)
  call t%assert_eq_str(s%repeat(-5), '', __FILE__, __LINE__)

  ! at(idx): 1-based, negative index, out-of-bounds safe
  s = 'abcdef'
  call t%assert_eq_str(s%at(1), 'a', __FILE__, __LINE__)
  call t%assert_eq_str(s%at(6), 'f', __FILE__, __LINE__)
  call t%assert_eq_str(s%at(-1), 'f', __FILE__, __LINE__)
  call t%assert_eq_str(s%at(-6), 'a', __FILE__, __LINE__)
  call t%assert_eq_str(s%at(0), '', __FILE__, __LINE__)
  call t%assert_eq_str(s%at(7), '', __FILE__, __LINE__)
  call t%assert_eq_str(s%at(-7), '', __FILE__, __LINE__)
  call t%assert_eq_str(uninit%at(1), '', __FILE__, __LINE__)

  ! slice(start, end, step): positive, negative indices, clamping, reverse step
  call t%assert_eq_str(s%slice(2, 5), 'bcde', __FILE__, __LINE__)
  call t%assert_eq_str(s%slice(2, 5, 2), 'bd', __FILE__, __LINE__)
  call t%assert_eq_str(s%slice(-3, -1), 'def', __FILE__, __LINE__)
  call t%assert_eq_str(s%slice(1, 100), 'abcdef', __FILE__, __LINE__)
  call t%assert_eq_str(s%slice(-100, 3), 'abc', __FILE__, __LINE__)
  call t%assert_eq_str(s%slice(5, 2), '', __FILE__, __LINE__)
  call t%assert_eq_str(s%slice(step=-1), 'fedcba', __FILE__, __LINE__)
  call t%assert_eq_str(s%slice(5, 2, -1), 'edcb', __FILE__, __LINE__)
  call t%assert_eq_str(s%slice(6, 1, -2), 'fdb', __FILE__, __LINE__)
  call t%assert_eq_str(s%slice(1, 6, 0), '', __FILE__, __LINE__)

  ! count (including full-string match, empty substring no-infinite-loop, string_t overload)
  s = '0123456123456123456123456'
  call t%assert_eq_int(s%count('123'), 4, __FILE__, __LINE__)
  call t%assert_eq_int(s%count(string_t('123')), 4, __FILE__, __LINE__)
  tmp = 'abc'
  call t%assert_eq_int(tmp%count('abc'), 1, __FILE__, __LINE__)
  call t%assert_eq_int(tmp%count(''), 0, __FILE__, __LINE__)
  tmp = 'aaa'
  call t%assert_eq_int(tmp%count('aa'), 1, __FILE__, __LINE__)
  call t%assert_eq_int(uninit%count('a'), 0, __FILE__, __LINE__)

  ! index / contains / scan / verify (char and string_t overloads)
  call t%assert_eq_int(s%index('34'), 4, __FILE__, __LINE__)
  call t%assert_eq_int(s%index(string_t('56'), back=.true.), 24, __FILE__, __LINE__)
  call t%assert_true(s%contains('456'), 'contains char', __FILE__, __LINE__)
  call t%assert_true(s%contains(string_t('012')), 'contains str', __FILE__, __LINE__)
  call t%assert_false(s%contains('999'), 'not contains', __FILE__, __LINE__)

  s = 'abcdefg'
  call t%assert_eq_int(s%scan('cf'), 3, __FILE__, __LINE__)
  call t%assert_eq_int(s%scan(string_t('cf'), back=.true.), 6, __FILE__, __LINE__)
  call t%assert_eq_int(s%verify('ad'), 2, __FILE__, __LINE__)
  call t%assert_eq_int(s%verify(string_t('fg'), back=.true.), 5, __FILE__, __LINE__)

  ! starts_with / ends_with (clamping, negative indices, short slice protection, string_t overload)
  s = '123log.txt'
  call t%assert_true(s%starts_with('123'), 'starts_with 123', __FILE__, __LINE__)
  call t%assert_true(s%starts_with('og', 5, 15), 'starts_with clamped end', __FILE__, __LINE__)
  call t%assert_true(s%ends_with('.txt'), 'ends_with .txt', __FILE__, __LINE__)
  call t%assert_true(s%ends_with('txt', 8, 20), 'ends_with clamped end', __FILE__, __LINE__)
  call t%assert_true(s%ends_with('log', 1, 6), 'ends_with range', __FILE__, __LINE__)
  call t%assert_false(s%ends_with('123log', 4, 6), 'ends_with respects start', __FILE__, __LINE__)
  call t%assert_true(s%ends_with(string_t('og'), 1, -5), 'ends_with negative end', __FILE__, __LINE__)
  call t%assert_true(empty%starts_with(''), 'empty starts_with empty', __FILE__, __LINE__)
  call t%assert_true(empty%ends_with(''), 'empty ends_with empty', __FILE__, __LINE__)
  call t%assert_false(empty%starts_with('a'), 'empty starts_with a', __FILE__, __LINE__)
  call t%assert_false(s%starts_with('a', 50, 60), 'out-of-bounds starts_with', __FILE__, __LINE__)

  ! replace (all 4 combinations + count limit + empty old/new)
  s = 'one two one two one'
  call t%assert_eq_str(s%replace('one', '1'), '1 two 1 two 1', __FILE__, __LINE__)
  call t%assert_eq_str(s%replace('one', '1', count=2), '1 two 1 two one', __FILE__, __LINE__)
  call t%assert_eq_str(s%replace('one', '', count=1), ' two one two one', __FILE__, __LINE__)
  call t%assert_eq_str(s%replace('two', string_t('22')), 'one 22 one 22 one', __FILE__, __LINE__)
  call t%assert_eq_str(s%replace(string_t('one'), 'ONE', count=1), 'ONE two one two one', __FILE__, __LINE__)
  call t%assert_eq_str(s%replace(string_t(' '), string_t('_')), 'one_two_one_two_one', __FILE__, __LINE__)
  call t%assert_eq_str(s%replace('', 'x'), 'one two one two one', __FILE__, __LINE__)

  ! split & join
  s = '  alpha   beta' // achar(9) // 'gamma  '
  parts = s%split()
  call t%assert_eq_int(size(parts), 3, __FILE__, __LINE__)
  call t%assert_eq_str(parts(1), 'alpha', __FILE__, __LINE__)
  call t%assert_eq_str(parts(2), 'beta', __FILE__, __LINE__)
  call t%assert_eq_str(parts(3), 'gamma', __FILE__, __LINE__)

  parts = s%split(maxsplit=1)
  call t%assert_eq_int(size(parts), 2, __FILE__, __LINE__)
  call t%assert_eq_str(parts(1), 'alpha', __FILE__, __LINE__)
  call t%assert_eq_str(parts(2), 'beta' // achar(9) // 'gamma  ', __FILE__, __LINE__)

  s = ',a,,b,'
  parts = s%split(',')
  call t%assert_eq_int(size(parts), 5, __FILE__, __LINE__)
  call t%assert_eq_str(parts(1), '', __FILE__, __LINE__)
  call t%assert_eq_str(parts(2), 'a', __FILE__, __LINE__)
  call t%assert_eq_str(parts(3), '', __FILE__, __LINE__)
  call t%assert_eq_str(parts(4), 'b', __FILE__, __LINE__)
  call t%assert_eq_str(parts(5), '', __FILE__, __LINE__)

  sep = '::'
  s = 'x::y::z::w'
  parts = s%split(sep, maxsplit=2)
  call t%assert_eq_int(size(parts), 3, __FILE__, __LINE__)
  call t%assert_eq_str(parts(3), 'z::w', __FILE__, __LINE__)

  call t%assert_eq_str(sep%join(parts), 'x::y::z::w', __FILE__, __LINE__)
  tmp = '-'
  call t%assert_eq_str(tmp%join(['aa', 'bb', 'cc']), 'aa-bb-cc', __FILE__, __LINE__)

  ! In-place mutators: append, insert, erase
  s = 'hello'
  call s%append(' world')
  call t%assert_eq_str(s, 'hello world', __FILE__, __LINE__)
  call s%append(string_t('!'))
  call t%assert_eq_str(s, 'hello world!', __FILE__, __LINE__)

  call s%insert(6, ' Fortran')
  call t%assert_eq_str(s, 'hello Fortran world!', __FILE__, __LINE__)
  call s%insert(1, string_t('>> '))
  call t%assert_eq_str(s, '>> hello Fortran world!', __FILE__, __LINE__)

  call s%erase(1, 3)
  call t%assert_eq_str(s, 'hello Fortran world!', __FILE__, __LINE__)
  call s%erase(-1)
  call t%assert_eq_str(s, 'hello Fortran world', __FILE__, __LINE__)

  ! Elemental methods on string_t arrays
  arr = [string_t('  foo  '), string_t('  BAR  ')]
  arr = arr%strip()
  arr = arr%to_upper()
  call t%assert_eq_str(arr(1), 'FOO', __FILE__, __LINE__)
  call t%assert_eq_str(arr(2), 'BAR', __FILE__, __LINE__)

  call t%finish()
end program test_methods
