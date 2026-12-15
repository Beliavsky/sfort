! A pointer to a structure whose type has an ALLOCATABLE array component:
! not supported yet; an error when the statement is reached.
module m
  type :: t
    integer, allocatable :: a(:)
  end type
contains
  subroutine s(x)
    type(t), intent(in), target :: x
    type(t), pointer :: p
    p => x
    print *, associated(p)
  end subroutine
end module
program ptr_view_unsupported
  use m
  type(t) :: y
  print *, 'start'
  call s(y)
end program
! EXPECT-EXIT: 2
! EXPECT-STDERR: ptr_view_unsupported.f90:11:10: error: pointing to a type(t) variable is not supported yet, since it has array, deferred-length CHARACTER or ALLOCATABLE components of its own
