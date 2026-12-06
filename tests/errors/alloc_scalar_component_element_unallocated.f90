program t
type rec
   integer, allocatable :: age
end type
type(rec) :: v(3)
v(1)%age = 1
print *, v(1)%age + v(2)%age
end program t
! EXPECT-EXIT: 2
! EXPECT-STDERR: alloc_scalar_component_element_unallocated.f90:7:26: error: ALLOCATABLE variable "v%age" is not allocated
