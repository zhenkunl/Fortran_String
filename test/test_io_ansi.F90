program test_io_ansi
  use string, only: string_t
  use test_runner, only: test_suite_t
  implicit none

  type(test_suite_t) :: t
  type(string_t)     :: s1, s2, s3, r1, r2, r3, uninit
  character(len=64)  :: line_buf
  character(len=256) :: io_msg
  character(len=1), parameter :: ESC = achar(27)
  integer            :: u, ios

  call t%init('IOAndANSI')

  !--- ANSI colorize ---
  s1 = 'hello'
  call t%assert_eq_str(s1%colorize('red'), ESC // '[31mhello' // ESC // '[0m', __FILE__, __LINE__)
  call t%assert_eq_str(s1%colorize('BRIGHT_CYAN'), ESC // '[96mhello' // ESC // '[0m', __FILE__, __LINE__)
  call t%assert_eq_str(s1%colorize(bg='blue'), ESC // '[44mhello' // ESC // '[0m', __FILE__, __LINE__)
  call t%assert_eq_str(s1%colorize(fg='green', bg='black', style='bold,underline'), &
                       ESC // '[1;4;32;40mhello' // ESC // '[0m', __FILE__, __LINE__)
  call t%assert_eq_str(s1%colorize('unknown_color'), 'hello', __FILE__, __LINE__)
  call t%assert_eq_str(s1%colorize(), 'hello', __FILE__, __LINE__)

  !--- Formatted DTIO: write to internal file (DT, DT(width), unallocated) ---
  s1 = 'abc'
  line_buf = ''
  write(line_buf, '(dt)') s1
  call t%assert_eq_char(trim(line_buf), 'abc', __FILE__, __LINE__)

  line_buf = ''
  write(line_buf, '(dt(6))') s1
  call t%assert_eq_char(line_buf(1:6), '   abc', __FILE__, __LINE__)

  line_buf = 'zzzz'
  write(line_buf, '(dt)') uninit
  call t%assert_eq_char(trim(line_buf), '', __FILE__, __LINE__)

  !--- Formatted DTIO round-trip on scratch files (arbitrary long line, empty line, DT(width)) ---
  ! Note: unbounded DT reads consume characters until end-of-record; gfortran/flang
  ! return iostat=0 to the parent read while Intel ifx propagates iostat_eor.
  s1 = 'x'
  s1 = s1%repeat(600) // ' END'
  open(newunit=u, status='scratch', form='formatted', action='readwrite')
  write(u, '(dt)') s1
  rewind(u)
  io_msg = ''
  read(u, '(dt)', iostat=ios, iomsg=io_msg) r1
  if (ios /= 0 .and. .not. is_iostat_eor(ios)) then
    print '(a,i0,a,a)', 'DTIO r1 error ios=', ios, ' msg=', trim(io_msg)
  end if
  call t%assert_true(ios == 0 .or. is_iostat_eor(ios), 'long DT read status ok/eor', __FILE__, __LINE__)
  call t%assert_true(r1 == s1, 'long formatted line round-trip', __FILE__, __LINE__)
  close(u)

  s2 = ''
  open(newunit=u, status='scratch', form='formatted', action='readwrite')
  write(u, '(dt)') s2
  write(u, '(a)') ''
  rewind(u)
  io_msg = ''
  read(u, '(dt)', iostat=ios, iomsg=io_msg) r2
  if (ios /= 0 .and. .not. is_iostat_eor(ios)) then
    print '(a,i0,a,a)', 'DTIO r2 error ios=', ios, ' msg=', trim(io_msg)
  end if
  call t%assert_true(ios == 0 .or. is_iostat_eor(ios), 'empty DT read status ok/eor', __FILE__, __LINE__)
  call t%assert_eq_str(r2, '', __FILE__, __LINE__)
  close(u)

  s3 = '1234567890'
  open(newunit=u, status='scratch', form='formatted', action='readwrite')
  write(u, '(dt)') s3
  rewind(u)
  read(u, '(dt(5))', iostat=ios) r3
  call t%assert_eq_int(ios, 0, __FILE__, __LINE__)
  call t%assert_eq_str(r3, '12345', __FILE__, __LINE__)
  close(u)

  !--- List-directed formatted read ---
  open(newunit=u, status='scratch', form='formatted', action='readwrite')
  write(u, '(a)') '"hello world" "second"'
  write(u, '(a)') ''
  rewind(u)
  read(u, *, iostat=ios) r1, r2
  call t%assert_eq_int(ios, 0, __FILE__, __LINE__)
  call t%assert_eq_str(r1, 'hello world', __FILE__, __LINE__)
  call t%assert_eq_str(r2, 'second', __FILE__, __LINE__)
  close(u)

  !--- Unformatted DTIO round-trip (non-empty, empty, uninitialized, trailing spaces, multi-item) ---
  s1 = 'binary payload with spaces   '
  s2 = ''
  s3 = '0123456789'
  s3 = s3%repeat(100)

  open(newunit=u, status='scratch', form='unformatted', action='readwrite')
  write(u, iostat=ios) s1, s2, uninit, s3
  call t%assert_eq_int(ios, 0, __FILE__, __LINE__)
  rewind(u)

  read(u, iostat=ios) r1, r2, r3
  call t%assert_eq_int(ios, 0, __FILE__, __LINE__)
  call t%assert_true(r1 == s1, 'unformatted s1 exact match (with trailing spaces)', __FILE__, __LINE__)
  call t%assert_eq_str(r2, '', __FILE__, __LINE__)
  call t%assert_eq_str(r3, '', __FILE__, __LINE__)
  close(u)

  ! Separate read of all 4 items
  open(newunit=u, status='scratch', form='unformatted', action='readwrite')
  write(u) s1, s2, s3
  rewind(u)
  read(u, iostat=ios) r1, r2, r3
  call t%assert_eq_int(ios, 0, __FILE__, __LINE__)
  call t%assert_true(r1 == s1, 'unformatted multi r1', __FILE__, __LINE__)
  call t%assert_true(r2 == s2, 'unformatted multi r2', __FILE__, __LINE__)
  call t%assert_true(r3 == s3, 'unformatted multi r3', __FILE__, __LINE__)
  close(u)

  call t%finish()
end program test_io_ansi
