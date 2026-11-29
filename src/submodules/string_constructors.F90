!> Submodule implementing all `string_t` constructors.
submodule (string_type) string_constructors
  implicit none

contains

  module elemental function constructor_from_character(value) result(new)
    character(len=*), intent(in) :: value
    type(string_t)               :: new

    new%value_ = value
  end function constructor_from_character

  module elemental function constructor_from_int8(value, fmt) result(new)
    integer(i1), intent(in)                :: value
    character(len=*), intent(in), optional :: fmt
    type(string_t)                         :: new
    character(len=:), allocatable          :: buffer
    integer                                :: ios

    if (present(fmt)) then
      allocate(character(len=max(128, len(fmt) + 64)) :: buffer)
      write(buffer, normalize_fmt(fmt), iostat=ios) value
      if (ios == 0) then
        new%value_ = trim(buffer)
        return
      end if
      deallocate(buffer)
    end if

    allocate(character(len=32) :: buffer)
    write(buffer, '(i0)') value
    new%value_ = trim(buffer)
  end function constructor_from_int8

  module elemental function constructor_from_int16(value, fmt) result(new)
    integer(i2), intent(in)                :: value
    character(len=*), intent(in), optional :: fmt
    type(string_t)                         :: new
    character(len=:), allocatable          :: buffer
    integer                                :: ios

    if (present(fmt)) then
      allocate(character(len=max(128, len(fmt) + 64)) :: buffer)
      write(buffer, normalize_fmt(fmt), iostat=ios) value
      if (ios == 0) then
        new%value_ = trim(buffer)
        return
      end if
      deallocate(buffer)
    end if

    allocate(character(len=32) :: buffer)
    write(buffer, '(i0)') value
    new%value_ = trim(buffer)
  end function constructor_from_int16

  module elemental function constructor_from_int32(value, fmt) result(new)
    integer(i4), intent(in)                :: value
    character(len=*), intent(in), optional :: fmt
    type(string_t)                         :: new
    character(len=:), allocatable          :: buffer
    integer                                :: ios

    if (present(fmt)) then
      allocate(character(len=max(128, len(fmt) + 64)) :: buffer)
      write(buffer, normalize_fmt(fmt), iostat=ios) value
      if (ios == 0) then
        new%value_ = trim(buffer)
        return
      end if
      deallocate(buffer)
    end if

    allocate(character(len=32) :: buffer)
    write(buffer, '(i0)') value
    new%value_ = trim(buffer)
  end function constructor_from_int32

  module elemental function constructor_from_int64(value, fmt) result(new)
    integer(i8), intent(in)                :: value
    character(len=*), intent(in), optional :: fmt
    type(string_t)                         :: new
    character(len=:), allocatable          :: buffer
    integer                                :: ios

    if (present(fmt)) then
      allocate(character(len=max(128, len(fmt) + 64)) :: buffer)
      write(buffer, normalize_fmt(fmt), iostat=ios) value
      if (ios == 0) then
        new%value_ = trim(buffer)
        return
      end if
      deallocate(buffer)
    end if

    allocate(character(len=64) :: buffer)
    write(buffer, '(i0)') value
    new%value_ = trim(buffer)
  end function constructor_from_int64

  module elemental function constructor_from_real32(value, decimal_width, width) result(new)
    real(r4), intent(in)          :: value
    integer, intent(in), optional :: decimal_width
    integer, intent(in), optional :: width
    type(string_t)                :: new
    character(len=:), allocatable :: buffer
    character(len=64)             :: fmt_str
    integer                       :: buf_len, d

    buf_len = 256
    if (present(width)) buf_len = max(buf_len, width + 64)
    if (present(decimal_width)) buf_len = max(buf_len, decimal_width + 64)
    allocate(character(len=buf_len) :: buffer)

    if (present(decimal_width)) then
      d = max(1, decimal_width)
      write(fmt_str, '(a,i0,a)') '(g0.', d, ')'
      write(buffer, fmt_str) value
    else
      write(buffer, '(g0)') value
    end if

    new%value_ = trim(adjustl(buffer))
    if (present(width)) then
      if (width > len(new%value_)) then
        new%value_ = repeat(' ', width - len(new%value_)) // new%value_
      end if
    end if
  end function constructor_from_real32

  module elemental function constructor_from_real32_fmt(value, fmt, width) result(new)
    real(r4), intent(in)          :: value
    character(len=*), intent(in)  :: fmt
    integer, intent(in), optional :: width
    type(string_t)                :: new
    character(len=:), allocatable :: buffer
    integer                       :: buf_len, ios

    buf_len = max(256, len(fmt) + 128)
    if (present(width)) buf_len = max(buf_len, width + 64)
    allocate(character(len=buf_len) :: buffer)

    write(buffer, normalize_fmt(fmt), iostat=ios) value
    if (ios == 0) then
      new%value_ = trim(buffer)
    else
      write(buffer, '(g0)') value
      new%value_ = trim(adjustl(buffer))
    end if

    if (present(width)) then
      if (width > len(new%value_)) then
        new%value_ = repeat(' ', width - len(new%value_)) // new%value_
      end if
    end if
  end function constructor_from_real32_fmt

  module elemental function constructor_from_real64(value, decimal_width, width) result(new)
    real(r8), intent(in)          :: value
    integer, intent(in), optional :: decimal_width
    integer, intent(in), optional :: width
    type(string_t)                :: new
    character(len=:), allocatable :: buffer
    character(len=64)             :: fmt_str
    integer                       :: buf_len, d

    buf_len = 256
    if (present(width)) buf_len = max(buf_len, width + 64)
    if (present(decimal_width)) buf_len = max(buf_len, decimal_width + 64)
    allocate(character(len=buf_len) :: buffer)

    if (present(decimal_width)) then
      d = max(1, decimal_width)
      write(fmt_str, '(a,i0,a)') '(g0.', d, ')'
      write(buffer, fmt_str) value
    else
      write(buffer, '(g0)') value
    end if

    new%value_ = trim(adjustl(buffer))
    if (present(width)) then
      if (width > len(new%value_)) then
        new%value_ = repeat(' ', width - len(new%value_)) // new%value_
      end if
    end if
  end function constructor_from_real64

  module elemental function constructor_from_real64_fmt(value, fmt, width) result(new)
    real(r8), intent(in)          :: value
    character(len=*), intent(in)  :: fmt
    integer, intent(in), optional :: width
    type(string_t)                :: new
    character(len=:), allocatable :: buffer
    integer                       :: buf_len, ios

    buf_len = max(256, len(fmt) + 128)
    if (present(width)) buf_len = max(buf_len, width + 64)
    allocate(character(len=buf_len) :: buffer)

    write(buffer, normalize_fmt(fmt), iostat=ios) value
    if (ios == 0) then
      new%value_ = trim(buffer)
    else
      write(buffer, '(g0)') value
      new%value_ = trim(adjustl(buffer))
    end if

    if (present(width)) then
      if (width > len(new%value_)) then
        new%value_ = repeat(' ', width - len(new%value_)) // new%value_
      end if
    end if
  end function constructor_from_real64_fmt

#ifdef FORTRAN_STRING_HAS_REAL128
  module elemental function constructor_from_real128(value, decimal_width, width) result(new)
    real(r16), intent(in)         :: value
    integer, intent(in), optional :: decimal_width
    integer, intent(in), optional :: width
    type(string_t)                :: new
    character(len=:), allocatable :: buffer
    character(len=64)             :: fmt_str
    integer                       :: buf_len, d

    buf_len = 256
    if (present(width)) buf_len = max(buf_len, width + 64)
    if (present(decimal_width)) buf_len = max(buf_len, decimal_width + 64)
    allocate(character(len=buf_len) :: buffer)

    if (present(decimal_width)) then
      d = max(1, decimal_width)
      write(fmt_str, '(a,i0,a)') '(g0.', d, ')'
      write(buffer, fmt_str) value
    else
      write(buffer, '(g0)') value
    end if

    new%value_ = trim(adjustl(buffer))
    if (present(width)) then
      if (width > len(new%value_)) then
        new%value_ = repeat(' ', width - len(new%value_)) // new%value_
      end if
    end if
  end function constructor_from_real128

  module elemental function constructor_from_real128_fmt(value, fmt, width) result(new)
    real(r16), intent(in)         :: value
    character(len=*), intent(in)  :: fmt
    integer, intent(in), optional :: width
    type(string_t)                :: new
    character(len=:), allocatable :: buffer
    integer                       :: buf_len, ios

    buf_len = max(256, len(fmt) + 128)
    if (present(width)) buf_len = max(buf_len, width + 64)
    allocate(character(len=buf_len) :: buffer)

    write(buffer, normalize_fmt(fmt), iostat=ios) value
    if (ios == 0) then
      new%value_ = trim(buffer)
    else
      write(buffer, '(g0)') value
      new%value_ = trim(adjustl(buffer))
    end if

    if (present(width)) then
      if (width > len(new%value_)) then
        new%value_ = repeat(' ', width - len(new%value_)) // new%value_
      end if
    end if
  end function constructor_from_real128_fmt
#endif

  module elemental function constructor_from_complex32(value, decimal_width, width) result(new)
    complex(r4), intent(in)       :: value
    integer, intent(in), optional :: decimal_width
    integer, intent(in), optional :: width
    type(string_t)                :: new
    type(string_t)                :: re_s, im_s

    re_s = constructor_from_real32(real(value, kind=r4), decimal_width=decimal_width)
    im_s = constructor_from_real32(aimag(value), decimal_width=decimal_width)
    new%value_ = '(' // raw_value(re_s) // ',' // raw_value(im_s) // ')'

    if (present(width)) then
      if (width > len(new%value_)) then
        new%value_ = repeat(' ', width - len(new%value_)) // new%value_
      end if
    end if
  end function constructor_from_complex32

  module elemental function constructor_from_complex32_fmt(value, fmt, width) result(new)
    complex(r4), intent(in)       :: value
    character(len=*), intent(in)  :: fmt
    integer, intent(in), optional :: width
    type(string_t)                :: new
    type(string_t)                :: re_s, im_s

    re_s = constructor_from_real32_fmt(real(value, kind=r4), fmt)
    im_s = constructor_from_real32_fmt(aimag(value), fmt)
    new%value_ = '(' // raw_value(re_s) // ',' // raw_value(im_s) // ')'

    if (present(width)) then
      if (width > len(new%value_)) then
        new%value_ = repeat(' ', width - len(new%value_)) // new%value_
      end if
    end if
  end function constructor_from_complex32_fmt

  module elemental function constructor_from_complex64(value, decimal_width, width) result(new)
    complex(r8), intent(in)       :: value
    integer, intent(in), optional :: decimal_width
    integer, intent(in), optional :: width
    type(string_t)                :: new
    type(string_t)                :: re_s, im_s

    re_s = constructor_from_real64(real(value, kind=r8), decimal_width=decimal_width)
    im_s = constructor_from_real64(aimag(value), decimal_width=decimal_width)
    new%value_ = '(' // raw_value(re_s) // ',' // raw_value(im_s) // ')'

    if (present(width)) then
      if (width > len(new%value_)) then
        new%value_ = repeat(' ', width - len(new%value_)) // new%value_
      end if
    end if
  end function constructor_from_complex64

  module elemental function constructor_from_complex64_fmt(value, fmt, width) result(new)
    complex(r8), intent(in)       :: value
    character(len=*), intent(in)  :: fmt
    integer, intent(in), optional :: width
    type(string_t)                :: new
    type(string_t)                :: re_s, im_s

    re_s = constructor_from_real64_fmt(real(value, kind=r8), fmt)
    im_s = constructor_from_real64_fmt(aimag(value), fmt)
    new%value_ = '(' // raw_value(re_s) // ',' // raw_value(im_s) // ')'

    if (present(width)) then
      if (width > len(new%value_)) then
        new%value_ = repeat(' ', width - len(new%value_)) // new%value_
      end if
    end if
  end function constructor_from_complex64_fmt

#ifdef FORTRAN_STRING_HAS_REAL128
  module elemental function constructor_from_complex128(value, decimal_width, width) result(new)
    complex(r16), intent(in)      :: value
    integer, intent(in), optional :: decimal_width
    integer, intent(in), optional :: width
    type(string_t)                :: new
    type(string_t)                :: re_s, im_s

    re_s = constructor_from_real128(real(value, kind=r16), decimal_width=decimal_width)
    im_s = constructor_from_real128(aimag(value), decimal_width=decimal_width)
    new%value_ = '(' // raw_value(re_s) // ',' // raw_value(im_s) // ')'

    if (present(width)) then
      if (width > len(new%value_)) then
        new%value_ = repeat(' ', width - len(new%value_)) // new%value_
      end if
    end if
  end function constructor_from_complex128

  module elemental function constructor_from_complex128_fmt(value, fmt, width) result(new)
    complex(r16), intent(in)      :: value
    character(len=*), intent(in)  :: fmt
    integer, intent(in), optional :: width
    type(string_t)                :: new
    type(string_t)                :: re_s, im_s

    re_s = constructor_from_real128_fmt(real(value, kind=r16), fmt)
    im_s = constructor_from_real128_fmt(aimag(value), fmt)
    new%value_ = '(' // raw_value(re_s) // ',' // raw_value(im_s) // ')'

    if (present(width)) then
      if (width > len(new%value_)) then
        new%value_ = repeat(' ', width - len(new%value_)) // new%value_
      end if
    end if
  end function constructor_from_complex128_fmt
#endif

  module elemental function constructor_from_logical(value) result(new)
    logical, intent(in) :: value
    type(string_t)      :: new

    if (value) then
      new%value_ = 'True'
    else
      new%value_ = 'False'
    end if
  end function constructor_from_logical

end submodule string_constructors
