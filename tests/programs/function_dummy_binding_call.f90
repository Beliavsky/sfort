! A function's dummy without INTENT that the function passes as the object
! of a type-bound call, call self%ptr_at(...), to an INTENT(INOUT) dummy (as
! fortran-elements' sequence%at does): it may be changed, so it is not
! taken as INTENT(IN). A PURE function that passes a structure to a CLASS
! dummy (copied into a heap object, whose hidden column of dynamic types it
! sets).
module function_dummy_binding_call_m
  implicit none
  type :: seq
    integer :: n = 0
  contains
    procedure :: bump
  end type seq
  type :: lst
    integer :: k = 0
  contains
    procedure :: ext
  end type lst
contains
  subroutine bump(self, by)
    class(seq), intent(inout) :: self
    integer, intent(in) :: by
    self%n = self%n + by
  end subroutine bump

  integer function next(self)
    class(seq) :: self
    call self%bump(1)
    next = self%n
  end function next

  pure subroutine ext(self, s)
    class(lst), intent(inout) :: self
    class(seq), intent(in) :: s
    self%k = self%k + s%n
  end subroutine ext

  pure function from_seq(s) result(l)
    type(seq), intent(in) :: s
    type(lst) :: l
    call l%ext(s)
  end function from_seq
end module function_dummy_binding_call_m

program function_dummy_binding_call
  use function_dummy_binding_call_m
  implicit none
  type(seq) :: s
  type(lst) :: l
  integer :: a, b
  a = next(s)
  b = next(s)
  print *, a, b, s%n
  l = from_seq(s)
  print *, l%k
end program function_dummy_binding_call
