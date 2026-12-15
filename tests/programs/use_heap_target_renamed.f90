! A TARGET variable of a module that is the target of => in a program unit
! that uses it is held in a heap; its hidden handle comes with it through a
! default PRIVATE module, USE ... ONLY and a rename (fxarray's
! NULL_TOPOLOGY).
module topo
  implicit none
  private
  public :: base, child, null_topology
  type, abstract :: base
  contains
    procedure(get_if), deferred :: get_rank
  end type
  abstract interface
    integer function get_if(self)
      import base
      class(base), intent(in) :: self
    end function
  end interface
  type, extends(base) :: child
    integer :: k = 3
  contains
    procedure :: get_rank => child_get
  end type
  type(child), target, save :: null_topology
contains
  integer function child_get(self)
    class(child), intent(in) :: self
    child_get = self%k
  end function
end module

module user_only
  use topo, only: base, child, null_topology
  implicit none
contains
  subroutine show()
    class(base), pointer :: p
    p => null_topology
    select type (p)
    type is (child)
      print *, 'child', p%k
    end select
    print *, p%get_rank()
  end subroutine
end module

program use_heap_target_renamed
  use user_only
  use topo, only: base, nt => null_topology
  implicit none
  class(base), pointer :: q
  call show()
  q => nt
  nt%k = 9
  print *, q%get_rank()
  call show()
end program
