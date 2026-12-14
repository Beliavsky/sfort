! A pointer to a TARGET variable of derived type that is local to a
! procedure: not supported yet (only those of a module or the main program).
module m
  type :: t
    integer :: v = 1
  end type t
contains
  subroutine s()
    type(t), target :: x
    type(t), pointer :: p
    p => x
    print *, p%v
  end subroutine s
end module m
program ptr_to_local_target_variable
  use m
  call s()
end program ptr_to_local_target_variable
! EXPECT-EXIT: 1
! EXPECT-STDERR: ptr_to_local_target_variable.f90:11:10: error: pointing to a type(t) variable is not supported yet, except to a TARGET scalar of a module or the main program
