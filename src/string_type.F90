!> Core module defining the dynamic, variable-length `string_t` derived type
!> and its procedure interfaces.
!>
!> Implementations are split across Fortran 2008 submodules under
!> `src/submodules/` for clean separation of concerns and fast incremental builds.
module string_type
  use iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, &
                             r4 => real32, r8 => real64, &
#ifdef FORTRAN_STRING_HAS_REAL128
                             r16 => real128, &
#endif
                             iostat_end, iostat_eor
  implicit none
  private

  public :: string_t

  !> Default whitespace characters used by `strip`, `lstrip`, `rstrip`,
  !> `is_blank`, and whitespace `split`.
  character(len=*), parameter :: WHITESPACE_CHARS = ' ' // achar(9) // achar(10) // achar(13)

  !> Dynamic variable-length string type.
  !>
  !> An uninitialized `string_t` (whose internal `value_` component is
  !> unallocated) is transparently treated as the empty string `""` by all
  !> operators, constructors, and type-bound procedures.
  type :: string_t
    private
    character(len=:), allocatable :: value_
  contains
    private

    !--- Assignment ---
    ! Note: intrinsic string_t = string_t assignment already performs deep copy
    ! of the allocatable `value_` component and preserves automatic
    ! allocate-on-assignment for `type(string_t), allocatable :: arr(:)`.
    generic, public               :: assignment(=) => assign_character_to_string, &
                                                      assign_string_to_character
    procedure, private, pass(lhs) :: assign_character_to_string
    procedure, private, pass(rhs) :: assign_string_to_character

    !--- Concatenation ---
    generic, public               :: operator(//) => string_concat_string,    &
                                                     string_concat_character, &
                                                     character_concat_string
    procedure, private, pass(lhs) :: string_concat_string
    procedure, private, pass(lhs) :: string_concat_character
    procedure, private, pass(rhs) :: character_concat_string

    !--- Strict length-sensitive relational operators ---
    generic, public               :: operator(==) => string_eq_string,    &
                                                     string_eq_character, &
                                                     character_eq_string
    procedure, private, pass(lhs) :: string_eq_string
    procedure, private, pass(lhs) :: string_eq_character
    procedure, private, pass(rhs) :: character_eq_string

    generic, public               :: operator(/=) => string_ne_string,    &
                                                     string_ne_character, &
                                                     character_ne_string
    procedure, private, pass(lhs) :: string_ne_string
    procedure, private, pass(lhs) :: string_ne_character
    procedure, private, pass(rhs) :: character_ne_string

    generic, public               :: operator(>)  => string_gt_string,    &
                                                     string_gt_character, &
                                                     character_gt_string
    procedure, private, pass(lhs) :: string_gt_string
    procedure, private, pass(lhs) :: string_gt_character
    procedure, private, pass(rhs) :: character_gt_string

    generic, public               :: operator(>=) => string_ge_string,    &
                                                     string_ge_character, &
                                                     character_ge_string
    procedure, private, pass(lhs) :: string_ge_string
    procedure, private, pass(lhs) :: string_ge_character
    procedure, private, pass(rhs) :: character_ge_string

    generic, public               :: operator(<)  => string_lt_string,    &
                                                     string_lt_character, &
                                                     character_lt_string
    procedure, private, pass(lhs) :: string_lt_string
    procedure, private, pass(lhs) :: string_lt_character
    procedure, private, pass(rhs) :: character_lt_string

    generic, public               :: operator(<=) => string_le_string,    &
                                                     string_le_character, &
                                                     character_le_string
    procedure, private, pass(lhs) :: string_le_string
    procedure, private, pass(lhs) :: string_le_character
    procedure, private, pass(rhs) :: character_le_string

    !--- Conversion & basic inspection ---
    procedure, public, pass(self) :: char     => get_string_value
    procedure, public, pass(self) :: value    => get_string_value
    procedure, public, pass(self) :: len      => len_string
    procedure, public, pass(self) :: len_trim => len_trim_string

    !--- Trimming, stripping & alignment ---
    procedure, public, pass(self) :: trim    => trim_string
    procedure, public, pass(self) :: adjustl => adjustl_string
    procedure, public, pass(self) :: adjustr => adjustr_string
    generic, public               :: strip   => strip_char, strip_str
    procedure, private, pass(self):: strip_char
    procedure, private, pass(self):: strip_str
    generic, public               :: lstrip  => lstrip_char, lstrip_str
    procedure, private, pass(self):: lstrip_char
    procedure, private, pass(self):: lstrip_str
    generic, public               :: rstrip  => rstrip_char, rstrip_str
    procedure, private, pass(self):: rstrip_char
    procedure, private, pass(self):: rstrip_str
    procedure, public, pass(self) :: ljust   => ljust_string
    procedure, public, pass(self) :: rjust   => rjust_string
    procedure, public, pass(self) :: center  => center_string

    !--- Case & transformation ---
    procedure, public, pass(self) :: reverse    => reverse_string
    procedure, public, pass(self) :: to_lower   => to_lower_string
    procedure, public, pass(self) :: to_upper   => to_upper_string
    procedure, public, pass(self) :: capitalize => capitalize_string
    procedure, public, pass(self) :: repeat     => repeat_string

    !--- Indexing & slicing ---
    procedure, public, pass(self) :: at    => string_at
    procedure, public, pass(self) :: slice => string_slice

    !--- Search, match, replace, split & join ---
    generic, public               :: count       => count_char, count_str
    procedure, private, pass(self):: count_char
    procedure, private, pass(self):: count_str

    generic, public               :: index       => index_char, index_str
    procedure, private, pass(self):: index_char
    procedure, private, pass(self):: index_str

    generic, public               :: contains    => contains_char, contains_str
    procedure, private, pass(self):: contains_char
    procedure, private, pass(self):: contains_str

    generic, public               :: scan        => scan_char, scan_str
    procedure, private, pass(self):: scan_char
    procedure, private, pass(self):: scan_str

    generic, public               :: verify      => verify_char, verify_str
    procedure, private, pass(self):: verify_char
    procedure, private, pass(self):: verify_str

    generic, public               :: starts_with => starts_with_char, starts_with_str
    procedure, private, pass(self):: starts_with_char
    procedure, private, pass(self):: starts_with_str

    generic, public               :: ends_with   => ends_with_char, ends_with_str
    procedure, private, pass(self):: ends_with_char
    procedure, private, pass(self):: ends_with_str

    generic, public               :: replace     => replace_cc, replace_cs, replace_sc, replace_ss
    procedure, private, pass(self):: replace_cc
    procedure, private, pass(self):: replace_cs
    procedure, private, pass(self):: replace_sc
    procedure, private, pass(self):: replace_ss

    generic, public               :: split       => split_char, split_str
    procedure, private, pass(self):: split_char
    procedure, private, pass(self):: split_str

    generic, public               :: join        => join_str, join_char
    procedure, private, pass(self):: join_str
    procedure, private, pass(self):: join_char

    !--- In-place mutators ---
    generic, public               :: append => append_char, append_str
    procedure, private, pass(self):: append_char
    procedure, private, pass(self):: append_str

    generic, public               :: insert => insert_char, insert_str
    procedure, private, pass(self):: insert_char
    procedure, private, pass(self):: insert_str

    procedure, public, pass(self) :: erase  => erase_string

    !--- Character classification predicates ---
    procedure, public, pass(self) :: is_empty => is_empty_string
    procedure, public, pass(self) :: is_blank => is_blank_string
    procedure, public, pass(self) :: is_digit => is_digit_string
    procedure, public, pass(self) :: is_alpha => is_alpha_string
    procedure, public, pass(self) :: is_alnum => is_alnum_string
    procedure, public, pass(self) :: is_lower => is_lower_string
    procedure, public, pass(self) :: is_upper => is_upper_string

    !--- Numeric & logical parsing ---
    procedure, public, pass(self) :: to_int     => string_to_int32
    procedure, public, pass(self) :: to_int64   => string_to_int64
    procedure, public, pass(self) :: to_real    => string_to_real32
    procedure, public, pass(self) :: to_real64  => string_to_real64
    procedure, public, pass(self) :: to_logical => string_to_logical

    generic, public               :: to_number  => parse_int8, parse_int16, parse_int32, parse_int64, &
                                                   parse_real32, parse_real64,                        &
                                                   parse_complex32, parse_complex64,                  &
#ifdef FORTRAN_STRING_HAS_REAL128
                                                   parse_real128, parse_complex128,                   &
#endif
                                                   parse_logical
    procedure, private, pass(self):: parse_int8
    procedure, private, pass(self):: parse_int16
    procedure, private, pass(self):: parse_int32
    procedure, private, pass(self):: parse_int64
    procedure, private, pass(self):: parse_real32
    procedure, private, pass(self):: parse_real64
#ifdef FORTRAN_STRING_HAS_REAL128
    procedure, private, pass(self):: parse_real128
#endif
    procedure, private, pass(self):: parse_complex32
    procedure, private, pass(self):: parse_complex64
#ifdef FORTRAN_STRING_HAS_REAL128
    procedure, private, pass(self):: parse_complex128
#endif
    procedure, private, pass(self):: parse_logical

    !--- ANSI terminal colorizing ---
    procedure, public, pass(self) :: colorize => colorize_string

    !--- Derived-type I/O (DTIO) ---
    generic, public               :: write(formatted)   => write_formatted
    procedure, private, pass(dtv) :: write_formatted
    generic, public               :: read(formatted)    => read_formatted
    procedure, private, pass(dtv) :: read_formatted
    generic, public               :: write(unformatted) => write_unformatted
    procedure, private, pass(dtv) :: write_unformatted
    generic, public               :: read(unformatted)  => read_unformatted
    procedure, private, pass(dtv) :: read_unformatted
  end type string_t

  !--- Generic constructors ---
  interface string_t
    module procedure constructor_from_character
    module procedure constructor_from_int8
    module procedure constructor_from_int16
    module procedure constructor_from_int32
    module procedure constructor_from_int64
    module procedure constructor_from_real32
    module procedure constructor_from_real32_fmt
    module procedure constructor_from_real64
    module procedure constructor_from_real64_fmt
#ifdef FORTRAN_STRING_HAS_REAL128
    module procedure constructor_from_real128
    module procedure constructor_from_real128_fmt
#endif
    module procedure constructor_from_complex32
    module procedure constructor_from_complex32_fmt
    module procedure constructor_from_complex64
    module procedure constructor_from_complex64_fmt
#ifdef FORTRAN_STRING_HAS_REAL128
    module procedure constructor_from_complex128
    module procedure constructor_from_complex128_fmt
#endif
    module procedure constructor_from_logical
  end interface string_t

  !===========================================================================
  ! Separate module procedure interfaces (implemented in src/submodules/)
  !===========================================================================

  !--- Submodule: string_constructors ---
  interface
    module elemental function constructor_from_character(value) result(new)
      character(len=*), intent(in) :: value
      type(string_t)               :: new
    end function constructor_from_character

    module elemental function constructor_from_int8(value, fmt) result(new)
      integer(i1), intent(in)                :: value
      character(len=*), intent(in), optional :: fmt
      type(string_t)                         :: new
    end function constructor_from_int8

    module elemental function constructor_from_int16(value, fmt) result(new)
      integer(i2), intent(in)                :: value
      character(len=*), intent(in), optional :: fmt
      type(string_t)                         :: new
    end function constructor_from_int16

    module elemental function constructor_from_int32(value, fmt) result(new)
      integer(i4), intent(in)                :: value
      character(len=*), intent(in), optional :: fmt
      type(string_t)                         :: new
    end function constructor_from_int32

    module elemental function constructor_from_int64(value, fmt) result(new)
      integer(i8), intent(in)                :: value
      character(len=*), intent(in), optional :: fmt
      type(string_t)                         :: new
    end function constructor_from_int64

    module elemental function constructor_from_real32(value, decimal_width, width) result(new)
      real(r4), intent(in)          :: value
      integer, intent(in), optional :: decimal_width
      integer, intent(in), optional :: width
      type(string_t)                :: new
    end function constructor_from_real32

    module elemental function constructor_from_real32_fmt(value, fmt, width) result(new)
      real(r4), intent(in)          :: value
      character(len=*), intent(in)  :: fmt
      integer, intent(in), optional :: width
      type(string_t)                :: new
    end function constructor_from_real32_fmt

    module elemental function constructor_from_real64(value, decimal_width, width) result(new)
      real(r8), intent(in)          :: value
      integer, intent(in), optional :: decimal_width
      integer, intent(in), optional :: width
      type(string_t)                :: new
    end function constructor_from_real64

    module elemental function constructor_from_real64_fmt(value, fmt, width) result(new)
      real(r8), intent(in)          :: value
      character(len=*), intent(in)  :: fmt
      integer, intent(in), optional :: width
      type(string_t)                :: new
    end function constructor_from_real64_fmt

#ifdef FORTRAN_STRING_HAS_REAL128
    module elemental function constructor_from_real128(value, decimal_width, width) result(new)
      real(r16), intent(in)         :: value
      integer, intent(in), optional :: decimal_width
      integer, intent(in), optional :: width
      type(string_t)                :: new
    end function constructor_from_real128

    module elemental function constructor_from_real128_fmt(value, fmt, width) result(new)
      real(r16), intent(in)         :: value
      character(len=*), intent(in)  :: fmt
      integer, intent(in), optional :: width
      type(string_t)                :: new
    end function constructor_from_real128_fmt
#endif

    module elemental function constructor_from_complex32(value, decimal_width, width) result(new)
      complex(r4), intent(in)       :: value
      integer, intent(in), optional :: decimal_width
      integer, intent(in), optional :: width
      type(string_t)                :: new
    end function constructor_from_complex32

    module elemental function constructor_from_complex32_fmt(value, fmt, width) result(new)
      complex(r4), intent(in)       :: value
      character(len=*), intent(in)  :: fmt
      integer, intent(in), optional :: width
      type(string_t)                :: new
    end function constructor_from_complex32_fmt

    module elemental function constructor_from_complex64(value, decimal_width, width) result(new)
      complex(r8), intent(in)       :: value
      integer, intent(in), optional :: decimal_width
      integer, intent(in), optional :: width
      type(string_t)                :: new
    end function constructor_from_complex64

    module elemental function constructor_from_complex64_fmt(value, fmt, width) result(new)
      complex(r8), intent(in)       :: value
      character(len=*), intent(in)  :: fmt
      integer, intent(in), optional :: width
      type(string_t)                :: new
    end function constructor_from_complex64_fmt

#ifdef FORTRAN_STRING_HAS_REAL128
    module elemental function constructor_from_complex128(value, decimal_width, width) result(new)
      complex(r16), intent(in)      :: value
      integer, intent(in), optional :: decimal_width
      integer, intent(in), optional :: width
      type(string_t)                :: new
    end function constructor_from_complex128

    module elemental function constructor_from_complex128_fmt(value, fmt, width) result(new)
      complex(r16), intent(in)      :: value
      character(len=*), intent(in)  :: fmt
      integer, intent(in), optional :: width
      type(string_t)                :: new
    end function constructor_from_complex128_fmt
#endif

    module elemental function constructor_from_logical(value) result(new)
      logical, intent(in) :: value
      type(string_t)      :: new
    end function constructor_from_logical
  end interface

  !--- Submodule: string_operators ---
  interface
    module elemental subroutine assign_character_to_string(lhs, rhs)
      class(string_t), intent(inout) :: lhs
      character(len=*), intent(in)   :: rhs
    end subroutine assign_character_to_string

    module pure subroutine assign_string_to_character(lhs, rhs)
      character(len=:), allocatable, intent(out) :: lhs
      class(string_t), intent(in)                :: rhs
    end subroutine assign_string_to_character

    module elemental function string_concat_string(lhs, rhs) result(res)
      class(string_t), intent(in) :: lhs
      class(string_t), intent(in) :: rhs
      type(string_t)              :: res
    end function string_concat_string

    module elemental function string_concat_character(lhs, rhs) result(res)
      class(string_t), intent(in)  :: lhs
      character(len=*), intent(in) :: rhs
      type(string_t)               :: res
    end function string_concat_character

    module elemental function character_concat_string(lhs, rhs) result(res)
      character(len=*), intent(in) :: lhs
      class(string_t), intent(in)  :: rhs
      type(string_t)               :: res
    end function character_concat_string

    module elemental function string_eq_string(lhs, rhs) result(res)
      class(string_t), intent(in) :: lhs
      class(string_t), intent(in) :: rhs
      logical                     :: res
    end function string_eq_string

    module elemental function string_eq_character(lhs, rhs) result(res)
      class(string_t), intent(in)  :: lhs
      character(len=*), intent(in) :: rhs
      logical                      :: res
    end function string_eq_character

    module elemental function character_eq_string(lhs, rhs) result(res)
      character(len=*), intent(in) :: lhs
      class(string_t), intent(in)  :: rhs
      logical                      :: res
    end function character_eq_string

    module elemental function string_ne_string(lhs, rhs) result(res)
      class(string_t), intent(in) :: lhs
      class(string_t), intent(in) :: rhs
      logical                     :: res
    end function string_ne_string

    module elemental function string_ne_character(lhs, rhs) result(res)
      class(string_t), intent(in)  :: lhs
      character(len=*), intent(in) :: rhs
      logical                      :: res
    end function string_ne_character

    module elemental function character_ne_string(lhs, rhs) result(res)
      character(len=*), intent(in) :: lhs
      class(string_t), intent(in)  :: rhs
      logical                      :: res
    end function character_ne_string

    module elemental function string_gt_string(lhs, rhs) result(res)
      class(string_t), intent(in) :: lhs
      class(string_t), intent(in) :: rhs
      logical                     :: res
    end function string_gt_string

    module elemental function string_gt_character(lhs, rhs) result(res)
      class(string_t), intent(in)  :: lhs
      character(len=*), intent(in) :: rhs
      logical                      :: res
    end function string_gt_character

    module elemental function character_gt_string(lhs, rhs) result(res)
      character(len=*), intent(in) :: lhs
      class(string_t), intent(in)  :: rhs
      logical                      :: res
    end function character_gt_string

    module elemental function string_ge_string(lhs, rhs) result(res)
      class(string_t), intent(in) :: lhs
      class(string_t), intent(in) :: rhs
      logical                     :: res
    end function string_ge_string

    module elemental function string_ge_character(lhs, rhs) result(res)
      class(string_t), intent(in)  :: lhs
      character(len=*), intent(in) :: rhs
      logical                      :: res
    end function string_ge_character

    module elemental function character_ge_string(lhs, rhs) result(res)
      character(len=*), intent(in) :: lhs
      class(string_t), intent(in)  :: rhs
      logical                      :: res
    end function character_ge_string

    module elemental function string_lt_string(lhs, rhs) result(res)
      class(string_t), intent(in) :: lhs
      class(string_t), intent(in) :: rhs
      logical                     :: res
    end function string_lt_string

    module elemental function string_lt_character(lhs, rhs) result(res)
      class(string_t), intent(in)  :: lhs
      character(len=*), intent(in) :: rhs
      logical                      :: res
    end function string_lt_character

    module elemental function character_lt_string(lhs, rhs) result(res)
      character(len=*), intent(in) :: lhs
      class(string_t), intent(in)  :: rhs
      logical                      :: res
    end function character_lt_string

    module elemental function string_le_string(lhs, rhs) result(res)
      class(string_t), intent(in) :: lhs
      class(string_t), intent(in) :: rhs
      logical                     :: res
    end function string_le_string

    module elemental function string_le_character(lhs, rhs) result(res)
      class(string_t), intent(in)  :: lhs
      character(len=*), intent(in) :: rhs
      logical                      :: res
    end function string_le_character

    module elemental function character_le_string(lhs, rhs) result(res)
      character(len=*), intent(in) :: lhs
      class(string_t), intent(in)  :: rhs
      logical                      :: res
    end function character_le_string
  end interface

  !--- Submodule: string_methods ---
  interface
    module pure function get_string_value(self) result(string_value)
      class(string_t), intent(in)   :: self
      character(len=:), allocatable :: string_value
    end function get_string_value

    module elemental function len_string(self) result(length)
      class(string_t), intent(in) :: self
      integer                     :: length
    end function len_string

    module elemental function len_trim_string(self) result(length)
      class(string_t), intent(in) :: self
      integer                     :: length
    end function len_trim_string

    module elemental function trim_string(self) result(res)
      class(string_t), intent(in) :: self
      type(string_t)              :: res
    end function trim_string

    module elemental function adjustl_string(self) result(res)
      class(string_t), intent(in) :: self
      type(string_t)              :: res
    end function adjustl_string

    module elemental function adjustr_string(self) result(res)
      class(string_t), intent(in) :: self
      type(string_t)              :: res
    end function adjustr_string

    module elemental function strip_char(self, chars) result(res)
      class(string_t), intent(in)            :: self
      character(len=*), intent(in), optional :: chars
      type(string_t)                         :: res
    end function strip_char

    module elemental function strip_str(self, chars) result(res)
      class(string_t), intent(in) :: self
      class(string_t), intent(in) :: chars
      type(string_t)              :: res
    end function strip_str

    module elemental function lstrip_char(self, chars) result(res)
      class(string_t), intent(in)            :: self
      character(len=*), intent(in), optional :: chars
      type(string_t)                         :: res
    end function lstrip_char

    module elemental function lstrip_str(self, chars) result(res)
      class(string_t), intent(in) :: self
      class(string_t), intent(in) :: chars
      type(string_t)              :: res
    end function lstrip_str

    module elemental function rstrip_char(self, chars) result(res)
      class(string_t), intent(in)            :: self
      character(len=*), intent(in), optional :: chars
      type(string_t)                         :: res
    end function rstrip_char

    module elemental function rstrip_str(self, chars) result(res)
      class(string_t), intent(in) :: self
      class(string_t), intent(in) :: chars
      type(string_t)              :: res
    end function rstrip_str

    module elemental function ljust_string(self, width, fillchar) result(res)
      class(string_t), intent(in)            :: self
      integer, intent(in)                    :: width
      character(len=*), intent(in), optional :: fillchar
      type(string_t)                         :: res
    end function ljust_string

    module elemental function rjust_string(self, width, fillchar) result(res)
      class(string_t), intent(in)            :: self
      integer, intent(in)                    :: width
      character(len=*), intent(in), optional :: fillchar
      type(string_t)                         :: res
    end function rjust_string

    module elemental function center_string(self, width, fillchar) result(res)
      class(string_t), intent(in)            :: self
      integer, intent(in)                    :: width
      character(len=*), intent(in), optional :: fillchar
      type(string_t)                         :: res
    end function center_string

    module elemental function reverse_string(self) result(res)
      class(string_t), intent(in) :: self
      type(string_t)              :: res
    end function reverse_string

    module elemental function to_lower_string(self) result(res)
      class(string_t), intent(in) :: self
      type(string_t)              :: res
    end function to_lower_string

    module elemental function to_upper_string(self) result(res)
      class(string_t), intent(in) :: self
      type(string_t)              :: res
    end function to_upper_string

    module elemental function capitalize_string(self) result(res)
      class(string_t), intent(in) :: self
      type(string_t)              :: res
    end function capitalize_string

    module elemental function repeat_string(self, ncopies) result(res)
      class(string_t), intent(in) :: self
      integer, intent(in)         :: ncopies
      type(string_t)              :: res
    end function repeat_string

    module elemental function string_at(self, idx) result(res)
      class(string_t), intent(in) :: self
      integer, intent(in)         :: idx
      type(string_t)              :: res
    end function string_at

    module elemental function string_slice(self, start, end, step) result(res)
      class(string_t), intent(in)   :: self
      integer, intent(in), optional :: start
      integer, intent(in), optional :: end
      integer, intent(in), optional :: step
      type(string_t)                :: res
    end function string_slice

    module elemental function count_char(self, substring) result(number)
      class(string_t), intent(in)  :: self
      character(len=*), intent(in) :: substring
      integer                      :: number
    end function count_char

    module elemental function count_str(self, substring) result(number)
      class(string_t), intent(in) :: self
      class(string_t), intent(in) :: substring
      integer                     :: number
    end function count_str

    module elemental function index_char(self, substring, back) result(idx)
      class(string_t), intent(in)   :: self
      character(len=*), intent(in)  :: substring
      logical, intent(in), optional :: back
      integer                       :: idx
    end function index_char

    module elemental function index_str(self, substring, back) result(idx)
      class(string_t), intent(in)   :: self
      class(string_t), intent(in)   :: substring
      logical, intent(in), optional :: back
      integer                       :: idx
    end function index_str

    module elemental function contains_char(self, substring) result(res)
      class(string_t), intent(in)  :: self
      character(len=*), intent(in) :: substring
      logical                      :: res
    end function contains_char

    module elemental function contains_str(self, substring) result(res)
      class(string_t), intent(in) :: self
      class(string_t), intent(in) :: substring
      logical                     :: res
    end function contains_str

    module elemental function scan_char(self, set, back) result(idx)
      class(string_t), intent(in)   :: self
      character(len=*), intent(in)  :: set
      logical, intent(in), optional :: back
      integer                       :: idx
    end function scan_char

    module elemental function scan_str(self, set, back) result(idx)
      class(string_t), intent(in)   :: self
      class(string_t), intent(in)   :: set
      logical, intent(in), optional :: back
      integer                       :: idx
    end function scan_str

    module elemental function verify_char(self, set, back) result(idx)
      class(string_t), intent(in)   :: self
      character(len=*), intent(in)  :: set
      logical, intent(in), optional :: back
      integer                       :: idx
    end function verify_char

    module elemental function verify_str(self, set, back) result(idx)
      class(string_t), intent(in)   :: self
      class(string_t), intent(in)   :: set
      logical, intent(in), optional :: back
      integer                       :: idx
    end function verify_str

    module elemental function starts_with_char(self, prefix, start, end) result(res)
      class(string_t), intent(in)   :: self
      character(len=*), intent(in)  :: prefix
      integer, intent(in), optional :: start
      integer, intent(in), optional :: end
      logical                       :: res
    end function starts_with_char

    module elemental function starts_with_str(self, prefix, start, end) result(res)
      class(string_t), intent(in)   :: self
      class(string_t), intent(in)   :: prefix
      integer, intent(in), optional :: start
      integer, intent(in), optional :: end
      logical                       :: res
    end function starts_with_str

    module elemental function ends_with_char(self, suffix, start, end) result(res)
      class(string_t), intent(in)   :: self
      character(len=*), intent(in)  :: suffix
      integer, intent(in), optional :: start
      integer, intent(in), optional :: end
      logical                       :: res
    end function ends_with_char

    module elemental function ends_with_str(self, suffix, start, end) result(res)
      class(string_t), intent(in)   :: self
      class(string_t), intent(in)   :: suffix
      integer, intent(in), optional :: start
      integer, intent(in), optional :: end
      logical                       :: res
    end function ends_with_str

    module elemental function replace_cc(self, old, new, count) result(res)
      class(string_t), intent(in)   :: self
      character(len=*), intent(in)  :: old
      character(len=*), intent(in)  :: new
      integer, intent(in), optional :: count
      type(string_t)                :: res
    end function replace_cc

    module elemental function replace_cs(self, old, new, count) result(res)
      class(string_t), intent(in)   :: self
      character(len=*), intent(in)  :: old
      class(string_t), intent(in)   :: new
      integer, intent(in), optional :: count
      type(string_t)                :: res
    end function replace_cs

    module elemental function replace_sc(self, old, new, count) result(res)
      class(string_t), intent(in)   :: self
      class(string_t), intent(in)   :: old
      character(len=*), intent(in)  :: new
      integer, intent(in), optional :: count
      type(string_t)                :: res
    end function replace_sc

    module elemental function replace_ss(self, old, new, count) result(res)
      class(string_t), intent(in)   :: self
      class(string_t), intent(in)   :: old
      class(string_t), intent(in)   :: new
      integer, intent(in), optional :: count
      type(string_t)                :: res
    end function replace_ss

    module pure function split_char(self, sep, maxsplit) result(tokens)
      class(string_t), intent(in)            :: self
      character(len=*), intent(in), optional :: sep
      integer, intent(in), optional          :: maxsplit
      type(string_t), allocatable            :: tokens(:)
    end function split_char

    module pure function split_str(self, sep, maxsplit) result(tokens)
      class(string_t), intent(in)   :: self
      class(string_t), intent(in)   :: sep
      integer, intent(in), optional :: maxsplit
      type(string_t), allocatable   :: tokens(:)
    end function split_str

    module pure function join_str(self, items) result(res)
      class(string_t), intent(in) :: self
      class(string_t), intent(in) :: items(:)
      type(string_t)              :: res
    end function join_str

    module pure function join_char(self, items) result(res)
      class(string_t), intent(in)  :: self
      character(len=*), intent(in) :: items(:)
      type(string_t)               :: res
    end function join_char

    module elemental subroutine append_char(self, other)
      class(string_t), intent(inout) :: self
      character(len=*), intent(in)   :: other
    end subroutine append_char

    module elemental subroutine append_str(self, other)
      class(string_t), intent(inout) :: self
      class(string_t), intent(in)    :: other
    end subroutine append_str

    module elemental subroutine insert_char(self, pos, other)
      class(string_t), intent(inout) :: self
      integer, intent(in)            :: pos
      character(len=*), intent(in)   :: other
    end subroutine insert_char

    module elemental subroutine insert_str(self, pos, other)
      class(string_t), intent(inout) :: self
      integer, intent(in)            :: pos
      class(string_t), intent(in)    :: other
    end subroutine insert_str

    module elemental subroutine erase_string(self, start, end)
      class(string_t), intent(inout) :: self
      integer, intent(in)            :: start
      integer, intent(in), optional  :: end
    end subroutine erase_string
  end interface

  !--- Submodule: string_predicates ---
  interface
    module elemental function is_empty_string(self) result(res)
      class(string_t), intent(in) :: self
      logical                     :: res
    end function is_empty_string

    module elemental function is_blank_string(self) result(res)
      class(string_t), intent(in) :: self
      logical                     :: res
    end function is_blank_string

    module elemental function is_digit_string(self) result(res)
      class(string_t), intent(in) :: self
      logical                     :: res
    end function is_digit_string

    module elemental function is_alpha_string(self) result(res)
      class(string_t), intent(in) :: self
      logical                     :: res
    end function is_alpha_string

    module elemental function is_alnum_string(self) result(res)
      class(string_t), intent(in) :: self
      logical                     :: res
    end function is_alnum_string

    module elemental function is_lower_string(self) result(res)
      class(string_t), intent(in) :: self
      logical                     :: res
    end function is_lower_string

    module elemental function is_upper_string(self) result(res)
      class(string_t), intent(in) :: self
      logical                     :: res
    end function is_upper_string
  end interface

  !--- Submodule: string_numeric ---
  interface
    module elemental function string_to_int32(self, default) result(val)
      class(string_t), intent(in)        :: self
      integer(i4), intent(in), optional  :: default
      integer(i4)                        :: val
    end function string_to_int32

    module elemental function string_to_int64(self, default) result(val)
      class(string_t), intent(in)        :: self
      integer(i8), intent(in), optional  :: default
      integer(i8)                        :: val
    end function string_to_int64

    module elemental function string_to_real32(self, default) result(val)
      class(string_t), intent(in)       :: self
      real(r4), intent(in), optional    :: default
      real(r4)                          :: val
    end function string_to_real32

    module elemental function string_to_real64(self, default) result(val)
      class(string_t), intent(in)       :: self
      real(r8), intent(in), optional    :: default
      real(r8)                          :: val
    end function string_to_real64

    module elemental function string_to_logical(self, default) result(val)
      class(string_t), intent(in)     :: self
      logical, intent(in), optional   :: default
      logical                         :: val
    end function string_to_logical

    module elemental subroutine parse_int8(self, val, stat)
      class(string_t), intent(in)    :: self
      integer(i1), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine parse_int8

    module elemental subroutine parse_int16(self, val, stat)
      class(string_t), intent(in)    :: self
      integer(i2), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine parse_int16

    module elemental subroutine parse_int32(self, val, stat)
      class(string_t), intent(in)    :: self
      integer(i4), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine parse_int32

    module elemental subroutine parse_int64(self, val, stat)
      class(string_t), intent(in)    :: self
      integer(i8), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine parse_int64

    module elemental subroutine parse_real32(self, val, stat)
      class(string_t), intent(in)    :: self
      real(r4), intent(out)          :: val
      integer, intent(out), optional :: stat
    end subroutine parse_real32

    module elemental subroutine parse_real64(self, val, stat)
      class(string_t), intent(in)    :: self
      real(r8), intent(out)          :: val
      integer, intent(out), optional :: stat
    end subroutine parse_real64

#ifdef FORTRAN_STRING_HAS_REAL128
    module elemental subroutine parse_real128(self, val, stat)
      class(string_t), intent(in)    :: self
      real(r16), intent(out)         :: val
      integer, intent(out), optional :: stat
    end subroutine parse_real128
#endif

    module elemental subroutine parse_complex32(self, val, stat)
      class(string_t), intent(in)    :: self
      complex(r4), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine parse_complex32

    module elemental subroutine parse_complex64(self, val, stat)
      class(string_t), intent(in)    :: self
      complex(r8), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine parse_complex64

#ifdef FORTRAN_STRING_HAS_REAL128
    module elemental subroutine parse_complex128(self, val, stat)
      class(string_t), intent(in)    :: self
      complex(r16), intent(out)      :: val
      integer, intent(out), optional :: stat
    end subroutine parse_complex128
#endif

    module elemental subroutine parse_logical(self, val, stat)
      class(string_t), intent(in)    :: self
      logical, intent(out)           :: val
      integer, intent(out), optional :: stat
    end subroutine parse_logical
  end interface

  !--- Submodule: string_ansi ---
  interface
    module elemental function colorize_string(self, fg, bg, style) result(res)
      class(string_t), intent(in)            :: self
      character(len=*), intent(in), optional :: fg
      character(len=*), intent(in), optional :: bg
      character(len=*), intent(in), optional :: style
      type(string_t)                         :: res
    end function colorize_string
  end interface

  !--- Submodule: string_io ---
  interface
    module subroutine write_formatted(dtv, unit, iotype, v_list, iostat, iomsg)
      class(string_t), intent(in)     :: dtv
      integer, intent(in)             :: unit
      character(len=*), intent(in)    :: iotype
      integer, intent(in)             :: v_list(:)
      integer, intent(out)            :: iostat
      character(len=*), intent(inout) :: iomsg
    end subroutine write_formatted

    module subroutine read_formatted(dtv, unit, iotype, v_list, iostat, iomsg)
      class(string_t), intent(inout)  :: dtv
      integer, intent(in)             :: unit
      character(len=*), intent(in)    :: iotype
      integer, intent(in)             :: v_list(:)
      integer, intent(out)            :: iostat
      character(len=*), intent(inout) :: iomsg
    end subroutine read_formatted

    module subroutine write_unformatted(dtv, unit, iostat, iomsg)
      class(string_t), intent(in)     :: dtv
      integer, intent(in)             :: unit
      integer, intent(out)            :: iostat
      character(len=*), intent(inout) :: iomsg
    end subroutine write_unformatted

    module subroutine read_unformatted(dtv, unit, iostat, iomsg)
      class(string_t), intent(inout)  :: dtv
      integer, intent(in)             :: unit
      integer, intent(out)            :: iostat
      character(len=*), intent(inout) :: iomsg
    end subroutine read_unformatted
  end interface

  !--- Submodule: string_helpers (private internal helpers) ---
  interface
    module pure function raw_value(self) result(val)
      class(string_t), intent(in)   :: self
      character(len=:), allocatable :: val
    end function raw_value

    module elemental function raw_len(self) result(n)
      class(string_t), intent(in) :: self
      integer                     :: n
    end function raw_len

    module pure function compare_chars(a, b) result(cmp)
      character(len=*), intent(in) :: a
      character(len=*), intent(in) :: b
      integer                      :: cmp
    end function compare_chars

    module pure subroutine normalize_bounds(n, start_in, end_in, s_out, e_out, valid)
      integer, intent(in)           :: n
      integer, intent(in), optional :: start_in
      integer, intent(in), optional :: end_in
      integer, intent(out)          :: s_out
      integer, intent(out)          :: e_out
      logical, intent(out)          :: valid
    end subroutine normalize_bounds

    module pure function normalize_fmt(fmt) result(wrapped)
      character(len=*), intent(in)  :: fmt
      character(len=:), allocatable :: wrapped
    end function normalize_fmt
  end interface

end module string_type