!> Submodule implementing assignment, concatenation, and strict length-sensitive
!> relational operators for `string_t`.
submodule (string_type) string_operators
  implicit none

contains

  !--- assignment(=) ---

  module elemental subroutine assign_character_to_string(lhs, rhs)
    class(string_t), intent(inout) :: lhs
    character(len=*), intent(in)   :: rhs

    lhs%value_ = rhs
  end subroutine assign_character_to_string

  module pure subroutine assign_string_to_character(lhs, rhs)
    character(len=:), allocatable, intent(out) :: lhs
    class(string_t), intent(in)                :: rhs

    lhs = raw_value(rhs)
  end subroutine assign_string_to_character

  !--- operator(//) ---

  module elemental function string_concat_string(lhs, rhs) result(res)
    class(string_t), intent(in) :: lhs
    class(string_t), intent(in) :: rhs
    type(string_t)              :: res

    res%value_ = raw_value(lhs) // raw_value(rhs)
  end function string_concat_string

  module elemental function string_concat_character(lhs, rhs) result(res)
    class(string_t), intent(in)  :: lhs
    character(len=*), intent(in) :: rhs
    type(string_t)               :: res

    res%value_ = raw_value(lhs) // rhs
  end function string_concat_character

  module elemental function character_concat_string(lhs, rhs) result(res)
    character(len=*), intent(in) :: lhs
    class(string_t), intent(in)  :: rhs
    type(string_t)               :: res

    res%value_ = lhs // raw_value(rhs)
  end function character_concat_string

  !--- operator(==) ---

  module elemental function string_eq_string(lhs, rhs) result(res)
    class(string_t), intent(in) :: lhs
    class(string_t), intent(in) :: rhs
    logical                     :: res

    res = (compare_chars(raw_value(lhs), raw_value(rhs)) == 0)
  end function string_eq_string

  module elemental function string_eq_character(lhs, rhs) result(res)
    class(string_t), intent(in)  :: lhs
    character(len=*), intent(in) :: rhs
    logical                      :: res

    res = (compare_chars(raw_value(lhs), rhs) == 0)
  end function string_eq_character

  module elemental function character_eq_string(lhs, rhs) result(res)
    character(len=*), intent(in) :: lhs
    class(string_t), intent(in)  :: rhs
    logical                      :: res

    res = (compare_chars(lhs, raw_value(rhs)) == 0)
  end function character_eq_string

  !--- operator(/=) ---

  module elemental function string_ne_string(lhs, rhs) result(res)
    class(string_t), intent(in) :: lhs
    class(string_t), intent(in) :: rhs
    logical                     :: res

    res = (compare_chars(raw_value(lhs), raw_value(rhs)) /= 0)
  end function string_ne_string

  module elemental function string_ne_character(lhs, rhs) result(res)
    class(string_t), intent(in)  :: lhs
    character(len=*), intent(in) :: rhs
    logical                      :: res

    res = (compare_chars(raw_value(lhs), rhs) /= 0)
  end function string_ne_character

  module elemental function character_ne_string(lhs, rhs) result(res)
    character(len=*), intent(in) :: lhs
    class(string_t), intent(in)  :: rhs
    logical                      :: res

    res = (compare_chars(lhs, raw_value(rhs)) /= 0)
  end function character_ne_string

  !--- operator(>) ---

  module elemental function string_gt_string(lhs, rhs) result(res)
    class(string_t), intent(in) :: lhs
    class(string_t), intent(in) :: rhs
    logical                     :: res

    res = (compare_chars(raw_value(lhs), raw_value(rhs)) > 0)
  end function string_gt_string

  module elemental function string_gt_character(lhs, rhs) result(res)
    class(string_t), intent(in)  :: lhs
    character(len=*), intent(in) :: rhs
    logical                      :: res

    res = (compare_chars(raw_value(lhs), rhs) > 0)
  end function string_gt_character

  module elemental function character_gt_string(lhs, rhs) result(res)
    character(len=*), intent(in) :: lhs
    class(string_t), intent(in)  :: rhs
    logical                      :: res

    res = (compare_chars(lhs, raw_value(rhs)) > 0)
  end function character_gt_string

  !--- operator(>=) ---

  module elemental function string_ge_string(lhs, rhs) result(res)
    class(string_t), intent(in) :: lhs
    class(string_t), intent(in) :: rhs
    logical                     :: res

    res = (compare_chars(raw_value(lhs), raw_value(rhs)) >= 0)
  end function string_ge_string

  module elemental function string_ge_character(lhs, rhs) result(res)
    class(string_t), intent(in)  :: lhs
    character(len=*), intent(in) :: rhs
    logical                      :: res

    res = (compare_chars(raw_value(lhs), rhs) >= 0)
  end function string_ge_character

  module elemental function character_ge_string(lhs, rhs) result(res)
    character(len=*), intent(in) :: lhs
    class(string_t), intent(in)  :: rhs
    logical                      :: res

    res = (compare_chars(lhs, raw_value(rhs)) >= 0)
  end function character_ge_string

  !--- operator(<) ---

  module elemental function string_lt_string(lhs, rhs) result(res)
    class(string_t), intent(in) :: lhs
    class(string_t), intent(in) :: rhs
    logical                     :: res

    res = (compare_chars(raw_value(lhs), raw_value(rhs)) < 0)
  end function string_lt_string

  module elemental function string_lt_character(lhs, rhs) result(res)
    class(string_t), intent(in)  :: lhs
    character(len=*), intent(in) :: rhs
    logical                      :: res

    res = (compare_chars(raw_value(lhs), rhs) < 0)
  end function string_lt_character

  module elemental function character_lt_string(lhs, rhs) result(res)
    character(len=*), intent(in) :: lhs
    class(string_t), intent(in)  :: rhs
    logical                      :: res

    res = (compare_chars(lhs, raw_value(rhs)) < 0)
  end function character_lt_string

  !--- operator(<=) ---

  module elemental function string_le_string(lhs, rhs) result(res)
    class(string_t), intent(in) :: lhs
    class(string_t), intent(in) :: rhs
    logical                     :: res

    res = (compare_chars(raw_value(lhs), raw_value(rhs)) <= 0)
  end function string_le_string

  module elemental function string_le_character(lhs, rhs) result(res)
    class(string_t), intent(in)  :: lhs
    character(len=*), intent(in) :: rhs
    logical                      :: res

    res = (compare_chars(raw_value(lhs), rhs) <= 0)
  end function string_le_character

  module elemental function character_le_string(lhs, rhs) result(res)
    character(len=*), intent(in) :: lhs
    class(string_t), intent(in)  :: rhs
    logical                      :: res

    res = (compare_chars(lhs, raw_value(rhs)) <= 0)
  end function character_le_string

end submodule string_operators
