!> Submodule implementing strict string-to-number and logical parsing
!> (`to_int*`, `to_real*`, `to_logical`, and generic `to_number`).
submodule (string_type) string_numeric
  implicit none

contains

  pure function strip_ws(s) result(out)
    character(len=*), intent(in)  :: s
    character(len=:), allocatable :: out
    integer                       :: i, j

    if (len(s) == 0) then
      out = ''
      return
    end if
    i = verify(s, WHITESPACE_CHARS)
    if (i == 0) then
      out = ''
    else
      j = verify(s, WHITESPACE_CHARS, back=.true.)
      out = s(i:j)
    end if
  end function strip_ws

  pure function is_valid_int_token(s) result(ok)
    character(len=*), intent(in) :: s
    logical                      :: ok
    integer                      :: i, n, start_idx

    n = len(s)
    if (n == 0) then
      ok = .false.
      return
    end if

    start_idx = 1
    if (s(1:1) == '+' .or. s(1:1) == '-') then
      if (n == 1) then
        ok = .false.
        return
      end if
      start_idx = 2
    end if

    ok = .true.
    do i = start_idx, n
      select case (s(i:i))
      case ('0':'9')
      case default
        ok = .false.
        return
      end select
    end do
  end function is_valid_int_token

  pure function has_forbidden_real_chars(s) result(bad)
    character(len=*), intent(in) :: s
    logical                      :: bad

    bad = (len(s) == 0) .or. (scan(s, '/,' // WHITESPACE_CHARS) > 0)
  end function has_forbidden_real_chars

  pure function is_valid_complex_wrapper(s) result(ok)
    character(len=*), intent(in) :: s
    logical                      :: ok
    integer                      :: n

    n = len(s)
    ok = (n >= 5)
    if (.not. ok) return
    ok = (s(1:1) == '(' .and. s(n:n) == ')' .and. index(s, '/') == 0 .and. index(s, ',') > 2)
  end function is_valid_complex_wrapper

  !--- Convenience elemental functions ---

  module elemental function string_to_int32(self, default) result(val)
    class(string_t), intent(in)       :: self
    integer(i4), intent(in), optional :: default
    integer(i4)                       :: val
    integer                           :: ios

    call parse_int32(self, val, stat=ios)
    if (ios /= 0) then
      if (present(default)) then
        val = default
      else
        val = 0_i4
      end if
    end if
  end function string_to_int32

  module elemental function string_to_int64(self, default) result(val)
    class(string_t), intent(in)       :: self
    integer(i8), intent(in), optional :: default
    integer(i8)                       :: val
    integer                           :: ios

    call parse_int64(self, val, stat=ios)
    if (ios /= 0) then
      if (present(default)) then
        val = default
      else
        val = 0_i8
      end if
    end if
  end function string_to_int64

  module elemental function string_to_real32(self, default) result(val)
    class(string_t), intent(in)    :: self
    real(r4), intent(in), optional :: default
    real(r4)                       :: val
    integer                        :: ios

    call parse_real32(self, val, stat=ios)
    if (ios /= 0) then
      if (present(default)) then
        val = default
      else
        val = 0.0_r4
      end if
    end if
  end function string_to_real32

  module elemental function string_to_real64(self, default) result(val)
    class(string_t), intent(in)    :: self
    real(r8), intent(in), optional :: default
    real(r8)                       :: val
    integer                        :: ios

    call parse_real64(self, val, stat=ios)
    if (ios /= 0) then
      if (present(default)) then
        val = default
      else
        val = 0.0_r8
      end if
    end if
  end function string_to_real64

  module elemental function string_to_logical(self, default) result(val)
    class(string_t), intent(in)   :: self
    logical, intent(in), optional :: default
    logical                       :: val
    integer                       :: ios

    call parse_logical(self, val, stat=ios)
    if (ios /= 0) then
      if (present(default)) then
        val = default
      else
        val = .false.
      end if
    end if
  end function string_to_logical

  !--- Generic elemental subroutines: to_number(val, stat) ---

  module elemental subroutine parse_int8(self, val, stat)
    class(string_t), intent(in)    :: self
    integer(i1), intent(out)       :: val
    integer, intent(out), optional :: stat
    character(len=:), allocatable  :: s
    integer                        :: ios

    val = 0_i1
    s = strip_ws(raw_value(self))
    if (.not. is_valid_int_token(s)) then
      ios = 1
    else
      read(s, *, iostat=ios) val
      if (ios /= 0) val = 0_i1
    end if
    if (present(stat)) stat = ios
  end subroutine parse_int8

  module elemental subroutine parse_int16(self, val, stat)
    class(string_t), intent(in)    :: self
    integer(i2), intent(out)       :: val
    integer, intent(out), optional :: stat
    character(len=:), allocatable  :: s
    integer                        :: ios

    val = 0_i2
    s = strip_ws(raw_value(self))
    if (.not. is_valid_int_token(s)) then
      ios = 1
    else
      read(s, *, iostat=ios) val
      if (ios /= 0) val = 0_i2
    end if
    if (present(stat)) stat = ios
  end subroutine parse_int16

  module elemental subroutine parse_int32(self, val, stat)
    class(string_t), intent(in)    :: self
    integer(i4), intent(out)       :: val
    integer, intent(out), optional :: stat
    character(len=:), allocatable  :: s
    integer                        :: ios

    val = 0_i4
    s = strip_ws(raw_value(self))
    if (.not. is_valid_int_token(s)) then
      ios = 1
    else
      read(s, *, iostat=ios) val
      if (ios /= 0) val = 0_i4
    end if
    if (present(stat)) stat = ios
  end subroutine parse_int32

  module elemental subroutine parse_int64(self, val, stat)
    class(string_t), intent(in)    :: self
    integer(i8), intent(out)       :: val
    integer, intent(out), optional :: stat
    character(len=:), allocatable  :: s
    integer                        :: ios

    val = 0_i8
    s = strip_ws(raw_value(self))
    if (.not. is_valid_int_token(s)) then
      ios = 1
    else
      read(s, *, iostat=ios) val
      if (ios /= 0) val = 0_i8
    end if
    if (present(stat)) stat = ios
  end subroutine parse_int64

  module elemental subroutine parse_real32(self, val, stat)
    class(string_t), intent(in)    :: self
    real(r4), intent(out)          :: val
    integer, intent(out), optional :: stat
    character(len=:), allocatable  :: s
    character(len=1)               :: leftover
    integer                        :: ios, ios2

    val = 0.0_r4
    s = strip_ws(raw_value(self))
    if (has_forbidden_real_chars(s)) then
      ios = 1
    else
      read(s, *, iostat=ios) val
      if (ios == 0) then
        read(s, *, iostat=ios2) val, leftover
        if (ios2 >= 0) then
          ios = 1
          val = 0.0_r4
        end if
      else
        val = 0.0_r4
      end if
    end if
    if (present(stat)) stat = ios
  end subroutine parse_real32

  module elemental subroutine parse_real64(self, val, stat)
    class(string_t), intent(in)    :: self
    real(r8), intent(out)          :: val
    integer, intent(out), optional :: stat
    character(len=:), allocatable  :: s
    character(len=1)               :: leftover
    integer                        :: ios, ios2

    val = 0.0_r8
    s = strip_ws(raw_value(self))
    if (has_forbidden_real_chars(s)) then
      ios = 1
    else
      read(s, *, iostat=ios) val
      if (ios == 0) then
        read(s, *, iostat=ios2) val, leftover
        if (ios2 >= 0) then
          ios = 1
          val = 0.0_r8
        end if
      else
        val = 0.0_r8
      end if
    end if
    if (present(stat)) stat = ios
  end subroutine parse_real64

#ifdef FORTRAN_STRING_HAS_REAL128
  module elemental subroutine parse_real128(self, val, stat)
    class(string_t), intent(in)    :: self
    real(r16), intent(out)         :: val
    integer, intent(out), optional :: stat
    character(len=:), allocatable  :: s
    character(len=1)               :: leftover
    integer                        :: ios, ios2

    val = 0.0_r16
    s = strip_ws(raw_value(self))
    if (has_forbidden_real_chars(s)) then
      ios = 1
    else
      read(s, *, iostat=ios) val
      if (ios == 0) then
        read(s, *, iostat=ios2) val, leftover
        if (ios2 >= 0) then
          ios = 1
          val = 0.0_r16
        end if
      else
        val = 0.0_r16
      end if
    end if
    if (present(stat)) stat = ios
  end subroutine parse_real128
#endif

  module elemental subroutine parse_complex32(self, val, stat)
    class(string_t), intent(in)    :: self
    complex(r4), intent(out)       :: val
    integer, intent(out), optional :: stat
    character(len=:), allocatable  :: s
    character(len=1)               :: leftover
    integer                        :: ios, ios2

    val = (0.0_r4, 0.0_r4)
    s = strip_ws(raw_value(self))
    if (.not. is_valid_complex_wrapper(s)) then
      ios = 1
    else
      read(s, *, iostat=ios) val
      if (ios == 0) then
        read(s, *, iostat=ios2) val, leftover
        if (ios2 >= 0) then
          ios = 1
          val = (0.0_r4, 0.0_r4)
        end if
      else
        val = (0.0_r4, 0.0_r4)
      end if
    end if
    if (present(stat)) stat = ios
  end subroutine parse_complex32

  module elemental subroutine parse_complex64(self, val, stat)
    class(string_t), intent(in)    :: self
    complex(r8), intent(out)       :: val
    integer, intent(out), optional :: stat
    character(len=:), allocatable  :: s
    character(len=1)               :: leftover
    integer                        :: ios, ios2

    val = (0.0_r8, 0.0_r8)
    s = strip_ws(raw_value(self))
    if (.not. is_valid_complex_wrapper(s)) then
      ios = 1
    else
      read(s, *, iostat=ios) val
      if (ios == 0) then
        read(s, *, iostat=ios2) val, leftover
        if (ios2 >= 0) then
          ios = 1
          val = (0.0_r8, 0.0_r8)
        end if
      else
        val = (0.0_r8, 0.0_r8)
      end if
    end if
    if (present(stat)) stat = ios
  end subroutine parse_complex64

#ifdef FORTRAN_STRING_HAS_REAL128
  module elemental subroutine parse_complex128(self, val, stat)
    class(string_t), intent(in)    :: self
    complex(r16), intent(out)      :: val
    integer, intent(out), optional :: stat
    character(len=:), allocatable  :: s
    character(len=1)               :: leftover
    integer                        :: ios, ios2

    val = (0.0_r16, 0.0_r16)
    s = strip_ws(raw_value(self))
    if (.not. is_valid_complex_wrapper(s)) then
      ios = 1
    else
      read(s, *, iostat=ios) val
      if (ios == 0) then
        read(s, *, iostat=ios2) val, leftover
        if (ios2 >= 0) then
          ios = 1
          val = (0.0_r16, 0.0_r16)
        end if
      else
        val = (0.0_r16, 0.0_r16)
      end if
    end if
    if (present(stat)) stat = ios
  end subroutine parse_complex128
#endif

  module elemental subroutine parse_logical(self, val, stat)
    class(string_t), intent(in)    :: self
    logical, intent(out)           :: val
    integer, intent(out), optional :: stat
    character(len=:), allocatable  :: s
    integer                        :: i, ios

    val = .false.
    s = strip_ws(raw_value(self))
    do i = 1, len(s)
      select case (s(i:i))
      case ('A':'Z')
        s(i:i) = achar(iachar(s(i:i)) + 32)
      case default
      end select
    end do

    ios = 0
    select case (s)
    case ('true', 't', '.true.', '1')
      val = .true.
    case ('false', 'f', '.false.', '0')
      val = .false.
    case default
      ios = 1
    end select

    if (present(stat)) stat = ios
  end subroutine parse_logical

end submodule string_numeric
