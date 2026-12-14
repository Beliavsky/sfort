! A CLASS ALLOCATABLE array component of the type's own type.
program p
implicit none
type :: node_t
  integer :: v = 0
  class(node_t), allocatable :: kids(:)
end type
type(node_t) :: a
print *, a%v
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: recursive_alloc_component_class.f90:6:3: error: a CLASS array component of its own type is not supported yet
