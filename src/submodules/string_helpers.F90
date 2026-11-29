!> Submodule implementing private internal helper procedures shared across
!> all `string_type` submodules.
submodule (string_type) string_helpers
  implicit none

contains

  module pure function raw_value(self) result(val)
    class(string_t), intent(in)   :: self
    character(len=:), allocatable :: val

    if (allocated(self%value_)) then
      val = self%value_
    else
      val = ''
    end if
  end function raw_value

  module elemental function raw_len(self) result(n)
    class(string_t), intent(in) :: self
    integer                     :: n

    if (allocated(self%value_)) then
      n = len(self%value_)
    else
      n = 0
    end if
  end function raw_len

  module pure function compare_chars(a, b) result(cmp)
    character(len=*), intent(in) :: a
    character(len=*), intent(in) :: b
    integer                      :: cmp
    integer                      :: i, la, lb, lmin, ca, cb

    la = len(a)
    lb = len(b)
    lmin = min(la, lb)
    cmp = 0

    do i = 1, lmin
      ca = iachar(a(i:i))
      cb = iachar(b(i:i))
      if (ca < cb) then
        cmp = -1
        return
      else if (ca > cb) then
        cmp = 1
        return
      end if
    end do

    if (la < lb) then
      cmp = -1
    else if (la > lb) then
      cmp = 1
    end if
  end function compare_chars

  module pure subroutine normalize_bounds(n, start_in, end_in, s_out, e_out, valid)
    integer, intent(in)           :: n
    integer, intent(in), optional :: start_in
    integer, intent(in), optional :: end_in
    integer, intent(out)          :: s_out
    integer, intent(out)          :: e_out
    logical, intent(out)          :: valid
    integer                       :: s, e

    if (n <= 0) then
      s_out = 1
      e_out = 0
      valid = .false.
      return
    end if

    if (present(start_in)) then
      if (start_in < 0) then
        s = n + 1 + start_in
      else
        s = start_in
      end if
    else
      s = 1
    end if

    if (present(end_in)) then
      if (end_in < 0) then
        e = n + 1 + end_in
      else
        e = end_in
      end if
    else
      e = n
    end if

    s = max(1, s)
    e = min(n, e)

    if (s > n .or. e < 1 .or. s > e) then
      s_out = 1
      e_out = 0
      valid = .false.
    else
      s_out = s
      e_out = e
      valid = .true.
    end if
  end subroutine normalize_bounds

  module pure function normalize_fmt(fmt) result(wrapped)
    character(len=*), intent(in)  :: fmt
    character(len=:), allocatable :: wrapped
    character(len=:), allocatable :: trimmed
    integer                       :: n

    trimmed = trim(adjustl(fmt))
    n = len(trimmed)
    if (n >= 2) then
      if (trimmed(1:1) == '(' .and. trimmed(n:n) == ')') then
        wrapped = trimmed
        return
      end if
    end if
    wrapped = '(' // trimmed // ')'
  end function normalize_fmt

end submodule string_helpers
