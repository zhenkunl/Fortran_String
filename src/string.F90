!> Public entry-point module for the Fortran_String library.
!>
!> Re-exports `string_t` while keeping internal implementation details private.
module string
  use string_type, only: string_t
  implicit none
  private

  public :: string_t
end module string