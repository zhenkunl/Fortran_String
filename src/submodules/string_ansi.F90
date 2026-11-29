!> Submodule implementing ANSI terminal styling and 16-color foreground/background
!> escape sequences for `string_t`.
submodule (string_type) string_ansi
  implicit none

  character(len=1), parameter :: ESC = achar(27)

contains

  pure function lower_ascii(s) result(out)
    character(len=*), intent(in)  :: s
    character(len=len(s))         :: out
    integer                       :: i

    out = s
    do i = 1, len(s)
      select case (out(i:i))
      case ('A':'Z')
        out(i:i) = achar(iachar(out(i:i)) + 32)
      case default
      end select
    end do
  end function lower_ascii

  pure subroutine append_code(codes, code)
    character(len=:), allocatable, intent(inout) :: codes
    character(len=*), intent(in)                 :: code

    if (len(code) == 0) return
    if (len(codes) == 0) then
      codes = code
    else
      codes = codes // ';' // code
    end if
  end subroutine append_code

  pure function fg_code(name) result(code)
    character(len=*), intent(in)  :: name
    character(len=:), allocatable :: code

    select case (trim(adjustl(lower_ascii(name))))
    case ('black');                         code = '30'
    case ('red');                           code = '31'
    case ('green');                         code = '32'
    case ('yellow');                        code = '33'
    case ('blue');                          code = '34'
    case ('magenta');                       code = '35'
    case ('cyan');                          code = '36'
    case ('white');                         code = '37'
    case ('bright_black', 'gray', 'grey');  code = '90'
    case ('bright_red');                    code = '91'
    case ('bright_green');                  code = '92'
    case ('bright_yellow');                 code = '93'
    case ('bright_blue');                   code = '94'
    case ('bright_magenta');                code = '95'
    case ('bright_cyan');                   code = '96'
    case ('bright_white');                  code = '97'
    case default;                           code = ''
    end select
  end function fg_code

  pure function bg_code(name) result(code)
    character(len=*), intent(in)  :: name
    character(len=:), allocatable :: code

    select case (trim(adjustl(lower_ascii(name))))
    case ('black');                         code = '40'
    case ('red');                           code = '41'
    case ('green');                         code = '42'
    case ('yellow');                        code = '43'
    case ('blue');                          code = '44'
    case ('magenta');                       code = '45'
    case ('cyan');                          code = '46'
    case ('white');                         code = '47'
    case ('bright_black', 'gray', 'grey');  code = '100'
    case ('bright_red');                    code = '101'
    case ('bright_green');                  code = '102'
    case ('bright_yellow');                 code = '103'
    case ('bright_blue');                   code = '104'
    case ('bright_magenta');                code = '105'
    case ('bright_cyan');                   code = '106'
    case ('bright_white');                  code = '107'
    case default;                           code = ''
    end select
  end function bg_code

  pure function style_code(name) result(code)
    character(len=*), intent(in)  :: name
    character(len=:), allocatable :: code

    select case (trim(adjustl(lower_ascii(name))))
    case ('bold');                    code = '1'
    case ('dim');                     code = '2'
    case ('italic');                  code = '3'
    case ('underline');               code = '4'
    case ('blink');                   code = '5'
    case ('reverse');                 code = '7'
    case ('hidden');                  code = '8'
    case ('strike', 'strikethrough'); code = '9'
    case default;                     code = ''
    end select
  end function style_code

  module elemental function colorize_string(self, fg, bg, style) result(res)
    class(string_t), intent(in)            :: self
    character(len=*), intent(in), optional :: fg
    character(len=*), intent(in), optional :: bg
    character(len=*), intent(in), optional :: style
    type(string_t)                         :: res
    character(len=:), allocatable          :: codes
    integer                                :: pos, tok_start, n_style
    character(len=1)                       :: ch

    codes = ''

    if (present(style)) then
      n_style = len(style)
      pos = 1
      do while (pos <= n_style)
        do while (pos <= n_style)
          ch = style(pos:pos)
          if (ch /= ',' .and. index(WHITESPACE_CHARS, ch) == 0) exit
          pos = pos + 1
        end do
        if (pos > n_style) exit
        tok_start = pos
        do while (pos <= n_style)
          ch = style(pos:pos)
          if (ch == ',' .or. index(WHITESPACE_CHARS, ch) /= 0) exit
          pos = pos + 1
        end do
        call append_code(codes, style_code(style(tok_start:pos - 1)))
      end do
    end if

    if (present(fg)) call append_code(codes, fg_code(fg))
    if (present(bg)) call append_code(codes, bg_code(bg))

    if (len(codes) > 0) then
      res%value_ = ESC // '[' // codes // 'm' // raw_value(self) // ESC // '[0m'
    else
      res%value_ = raw_value(self)
    end if
  end function colorize_string

end submodule string_ansi
