! A pointer to a component whose type has an ALLOCATABLE array component:
! not supported yet; an error when the statement is reached.
module m
  type :: t
    integer, allocatable :: a(:)
  end type
  type :: u
    integer :: k = 0
    type(t) :: inner
  end type
contains
  subroutine s(x)
    type(u), intent(in), target :: x
    type(t), pointer :: p
    p => x%inner
    print *, associated(p)
  end subroutine
end module
program ptr_view_unsupported
  use m
  type(u) :: y
  print *, 'start'
  call s(y)
end program
! EXPECT-EXIT: 2
! EXPECT-STDERR: ptr_view_unsupported.f90:15:12: error: pointing to a type(t) variable is not supported yet, since it has array, deferred-length CHARACTER or ALLOCATABLE components of its own
