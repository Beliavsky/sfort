! A tree type (an ALLOCATABLE array component of its own type) with an
! ELEMENTAL FINAL subroutine, which would finalize every level of the tree.
module m
implicit none
type :: node_t
  integer :: v = 0
  type(node_t), allocatable :: kids(:)
contains
  final :: fin
end type
contains
elemental impure subroutine fin(n)
  type(node_t), intent(inout) :: n
  print *, 'fin', n%v
end subroutine
end module
program p
use m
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
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: recursive_alloc_component_elemental_final.f90:29:23: error: finalization of an array component of type(node_t) inside type(node_t) (by a FINAL subroutine of rank 1 or ELEMENTAL, or of its components) is not supported yet
