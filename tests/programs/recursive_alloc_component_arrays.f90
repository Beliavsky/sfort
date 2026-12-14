! Arrays of a tree type (an ALLOCATABLE array component of its own type):
! whole-array assignment, element assignment and an ALLOCATABLE array
! component of another type given an array, each a deep copy; DEALLOCATE.
module recursive_alloc_component_arrays_m
implicit none
type :: node_t
  integer :: v = 0
  type(node_t), allocatable :: kids(:)
end type
type :: forest_t
  type(node_t), allocatable :: trees(:)
end type
end module
program recursive_alloc_component_arrays
use recursive_alloc_component_arrays_m
implicit none
type(node_t) :: a(3), b(3)
type(forest_t) :: f
a(2)%v = 2
allocate (a(2)%kids(2))
a(2)%kids(2)%v = 22
b = a
a(2)%kids(2)%v = -1
print *, b(2)%kids(2)%v, a(2)%kids(2)%v
a(1) = b(2)
b(2)%kids(2)%v = -2
print *, a(1)%kids(2)%v, b(2)%kids(2)%v
f%trees = b
print *, size(f%trees), f%trees(2)%kids(2)%v
deallocate (f%trees)
print *, allocated(f%trees), b(2)%kids(2)%v
end program recursive_alloc_component_arrays
