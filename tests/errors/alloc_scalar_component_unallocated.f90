program p
type :: rec
  real, allocatable :: w
end type
type(rec) :: r
print *, r%w
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: alloc_scalar_component_unallocated.f90:6:12: error: ALLOCATABLE variable "r%w" is not allocated
