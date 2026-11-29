!> Submodule implementing character classification predicates for `string_t`.
submodule (string_type) string_predicates
  implicit none

contains

  module elemental function is_empty_string(self) result(res)
    class(string_t), intent(in) :: self
    logical                     :: res

    res = (raw_len(self) == 0)
  end function is_empty_string

  module elemental function is_blank_string(self) result(res)
    class(string_t), intent(in) :: self
    logical                     :: res

    if (raw_len(self) == 0) then
      res = .true.
    else
      res = (verify(self%value_, WHITESPACE_CHARS) == 0)
    end if
  end function is_blank_string

  module elemental function is_digit_string(self) result(res)
    class(string_t), intent(in) :: self
    logical                     :: res
    integer                     :: i, n

    n = raw_len(self)
    if (n == 0) then
      res = .false.
      return
    end if

    res = .true.
    do i = 1, n
      select case (self%value_(i:i))
      case ('0':'9')
      case default
        res = .false.
        return
      end select
    end do
  end function is_digit_string

  module elemental function is_alpha_string(self) result(res)
    class(string_t), intent(in) :: self
    logical                     :: res
    integer                     :: i, n

    n = raw_len(self)
    if (n == 0) then
      res = .false.
      return
    end if

    res = .true.
    do i = 1, n
      select case (self%value_(i:i))
      case ('a':'z', 'A':'Z')
      case default
        res = .false.
        return
      end select
    end do
  end function is_alpha_string

  module elemental function is_alnum_string(self) result(res)
    class(string_t), intent(in) :: self
    logical                     :: res
    integer                     :: i, n

    n = raw_len(self)
    if (n == 0) then
      res = .false.
      return
    end if

    res = .true.
    do i = 1, n
      select case (self%value_(i:i))
      case ('a':'z', 'A':'Z', '0':'9')
      case default
        res = .false.
        return
      end select
    end do
  end function is_alnum_string

  module elemental function is_lower_string(self) result(res)
    class(string_t), intent(in) :: self
    logical                     :: res
    logical                     :: has_cased
    integer                     :: i, n

    n = raw_len(self)
    has_cased = .false.
    res = .false.

    do i = 1, n
      select case (self%value_(i:i))
      case ('A':'Z')
        return
      case ('a':'z')
        has_cased = .true.
      case default
      end select
    end do

    res = has_cased
  end function is_lower_string

  module elemental function is_upper_string(self) result(res)
    class(string_t), intent(in) :: self
    logical                     :: res
    logical                     :: has_cased
    integer                     :: i, n

    n = raw_len(self)
    has_cased = .false.
    res = .false.

    do i = 1, n
      select case (self%value_(i:i))
      case ('a':'z')
        return
      case ('A':'Z')
        has_cased = .true.
      case default
      end select
    end do

    res = has_cased
  end function is_upper_string

end submodule string_predicates
