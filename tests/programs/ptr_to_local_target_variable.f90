! A pointer to a TARGET variable of derived type that is local to a
! procedure (a view of it): reads and changes through the pointer reach
! the variable.
module m
  type :: t
    integer :: v = 1
    real :: r = 0.5
  end type t
contains
  subroutine s()
    type(t), target :: x
    type(t), pointer :: p
    p => x
    print *, p%v, p%r
    p%v = 5
    x%r = 2.5
    print *, x%v, p%r, associated(p, x)
  end subroutine s
end module m
program ptr_to_local_target_variable
  use m
  call s()
end program ptr_to_local_target_variable
