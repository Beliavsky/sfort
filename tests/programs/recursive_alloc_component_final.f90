! A tree type (an ALLOCATABLE array component of its own type) with a scalar
! FINAL subroutine: an array of it, its array component, has no
! finalization when deallocated (nor as a component of a finalized object),
! since no FINAL subroutine has its rank (as gfortran and ifx).
module recursive_alloc_component_final_m
implicit none
type :: node_t
  integer :: v = 0
  type(node_t), allocatable :: kids(:)
contains
  final :: fin
end type
contains
subroutine fin(n)
  type(node_t), intent(inout) :: n
  print *, 'fin', n%v
end subroutine
end module
program recursive_alloc_component_final
use recursive_alloc_component_final_m
implicit none
type(node_t), allocatable :: a
allocate (a)
a%v = 1
allocate (a%kids(2))
a%kids(1)%v = 11
a%kids(2)%v = 12
allocate (a%kids(2)%kids(1))
a%kids(2)%kids(1)%v = 121
print *, 'dealloc kids of 2'
deallocate (a%kids(2)%kids)
print *, 'dealloc a'
deallocate (a)
print *, 'end'
end program recursive_alloc_component_final
