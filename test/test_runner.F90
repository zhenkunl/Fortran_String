!> Lightweight zero-dependency test runner for Fortran_String CTest suites.
module test_runner
  use iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, &
                             r4 => real32, r8 => real64, &
#ifdef FORTRAN_STRING_HAS_REAL128
                             r16 => real128, &
#endif
                             error_unit
  use string, only: string_t
  implicit none
  private

  public :: test_suite_t

  type :: test_suite_t
    character(len=:), allocatable :: name
    integer                       :: passed = 0
    integer                       :: failed = 0
  contains
    procedure :: init
    procedure :: assert_true
    procedure :: assert_false
    procedure :: assert_eq_str
    procedure :: assert_eq_char
    procedure :: assert_eq_int
    procedure :: assert_eq_int64
    procedure :: assert_near_r4
    procedure :: assert_near_r8
#ifdef FORTRAN_STRING_HAS_REAL128
    procedure :: assert_near_r16
#endif
    procedure :: finish
  end type test_suite_t

contains

  subroutine init(self, name)
    class(test_suite_t), intent(inout) :: self
    character(len=*), intent(in)       :: name

    self%name = name
    self%passed = 0
    self%failed = 0
  end subroutine init

  subroutine record(self, ok, msg, file, line)
    class(test_suite_t), intent(inout) :: self
    logical, intent(in)                :: ok
    character(len=*), intent(in)       :: msg
    character(len=*), intent(in)       :: file
    integer, intent(in)                :: line

    if (ok) then
      self%passed = self%passed + 1
    else
      self%failed = self%failed + 1
      write(error_unit, '(a,a,a,i0,a,a)') '[FAIL] ', trim(file), ':', line, ' - ', trim(msg)
    end if
  end subroutine record

  subroutine assert_true(self, cond, msg, file, line)
    class(test_suite_t), intent(inout) :: self
    logical, intent(in)                :: cond
    character(len=*), intent(in)       :: msg
    character(len=*), intent(in)       :: file
    integer, intent(in)                :: line

    call record(self, cond, msg, file, line)
  end subroutine assert_true

  subroutine assert_false(self, cond, msg, file, line)
    class(test_suite_t), intent(inout) :: self
    logical, intent(in)                :: cond
    character(len=*), intent(in)       :: msg
    character(len=*), intent(in)       :: file
    integer, intent(in)                :: line

    call record(self, .not. cond, msg, file, line)
  end subroutine assert_false

  subroutine assert_eq_str(self, actual, expected, file, line)
    class(test_suite_t), intent(inout) :: self
    type(string_t), intent(in)         :: actual
    character(len=*), intent(in)       :: expected
    character(len=*), intent(in)       :: file
    integer, intent(in)                :: line
    logical                            :: ok

    ok = (actual == expected)
    if (ok) then
      call record(self, .true., '', file, line)
    else
      call record(self, .false., 'expected "' // expected // '" but got "' // actual%char() // '"', file, line)
    end if
  end subroutine assert_eq_str

  subroutine assert_eq_char(self, actual, expected, file, line)
    class(test_suite_t), intent(inout) :: self
    character(len=*), intent(in)       :: actual
    character(len=*), intent(in)       :: expected
    character(len=*), intent(in)       :: file
    integer, intent(in)                :: line
    logical                            :: ok

    ok = (len(actual) == len(expected)) .and. (actual == expected)
    if (ok) then
      call record(self, .true., '', file, line)
    else
      call record(self, .false., 'expected "' // expected // '" but got "' // actual // '"', file, line)
    end if
  end subroutine assert_eq_char

  subroutine assert_eq_int(self, actual, expected, file, line)
    class(test_suite_t), intent(inout) :: self
    integer(i4), intent(in)            :: actual
    integer(i4), intent(in)            :: expected
    character(len=*), intent(in)       :: file
    integer, intent(in)                :: line
    character(len=128)                 :: msg

    if (actual == expected) then
      call record(self, .true., '', file, line)
    else
      write(msg, '(a,i0,a,i0)') 'expected ', expected, ' but got ', actual
      call record(self, .false., trim(msg), file, line)
    end if
  end subroutine assert_eq_int

  subroutine assert_eq_int64(self, actual, expected, file, line)
    class(test_suite_t), intent(inout) :: self
    integer(i8), intent(in)            :: actual
    integer(i8), intent(in)            :: expected
    character(len=*), intent(in)       :: file
    integer, intent(in)                :: line
    character(len=128)                 :: msg

    if (actual == expected) then
      call record(self, .true., '', file, line)
    else
      write(msg, '(a,i0,a,i0)') 'expected ', expected, ' but got ', actual
      call record(self, .false., trim(msg), file, line)
    end if
  end subroutine assert_eq_int64

  subroutine assert_near_r4(self, actual, expected, tol, file, line)
    class(test_suite_t), intent(inout) :: self
    real(r4), intent(in)               :: actual, expected, tol
    character(len=*), intent(in)       :: file
    integer, intent(in)                :: line
    character(len=128)                 :: msg

    if (abs(actual - expected) <= tol) then
      call record(self, .true., '', file, line)
    else
      write(msg, '(a,g0,a,g0)') 'expected ', expected, ' but got ', actual
      call record(self, .false., trim(msg), file, line)
    end if
  end subroutine assert_near_r4

  subroutine assert_near_r8(self, actual, expected, tol, file, line)
    class(test_suite_t), intent(inout) :: self
    real(r8), intent(in)               :: actual, expected, tol
    character(len=*), intent(in)       :: file
    integer, intent(in)                :: line
    character(len=128)                 :: msg

    if (abs(actual - expected) <= tol) then
      call record(self, .true., '', file, line)
    else
      write(msg, '(a,g0,a,g0)') 'expected ', expected, ' but got ', actual
      call record(self, .false., trim(msg), file, line)
    end if
  end subroutine assert_near_r8

#ifdef FORTRAN_STRING_HAS_REAL128
  subroutine assert_near_r16(self, actual, expected, tol, file, line)
    class(test_suite_t), intent(inout) :: self
    real(r16), intent(in)              :: actual, expected, tol
    character(len=*), intent(in)       :: file
    integer, intent(in)                :: line
    character(len=128)                 :: msg

    if (abs(actual - expected) <= tol) then
      call record(self, .true., '', file, line)
    else
      write(msg, '(a,g0,a,g0)') 'expected ', expected, ' but got ', actual
      call record(self, .false., trim(msg), file, line)
    end if
  end subroutine assert_near_r16
#endif

  subroutine finish(self)
    class(test_suite_t), intent(in) :: self

    write(*, '(a,a,a,i0,a,i0,a)') '[', self%name, '] ', self%passed, ' passed, ', self%failed, ' failed.'
    if (self%failed > 0) error stop 1
  end subroutine finish

end module test_runner
