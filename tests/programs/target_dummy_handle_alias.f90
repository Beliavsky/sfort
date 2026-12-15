! Changes through a TARGET structure dummy's CLASS(*), POINTER and
! ALLOCATABLE CLASS components are seen at once through the actual (a
! TARGET module variable), and the other way round.
module m2
  implicit none
  type :: node_t
    integer :: n = 0
    type(node_t), pointer :: next => null()
  end type
  type :: base_t
    integer :: k = 1
  end type
  type :: box_t
    class(*), allocatable :: value
    type(node_t), pointer :: head => null()
    class(base_t), allocatable :: obj
  end type
  type(box_t), target :: g
contains
  subroutine fill(b)
    type(box_t), intent(inout), target :: b
    allocate (b%value, source=5)
    print *, allocated(g%value)
    allocate (b%head)
    print *, associated(g%head)
    allocate (b%obj)
    print *, allocated(g%obj)
    b%obj%k = 3
    print *, g%obj%k
    g%obj%k = 4
    print *, b%obj%k
    deallocate (g%value)
    print *, allocated(b%value)
  end subroutine
end module
program p
  use m2
  call fill(g)
  print *, allocated(g%value), associated(g%head), allocated(g%obj), g%obj%k
end program
