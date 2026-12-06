program p
real, allocatable :: x
print *, x + 1
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: alloc_scalar_unallocated.f90:3:10: error: ALLOCATABLE variable "x" is not allocated
