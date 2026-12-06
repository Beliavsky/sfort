program p
real, allocatable :: x
deallocate (x)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: alloc_scalar_deallocate.f90:3:13: error: ALLOCATABLE variable "x" is not allocated
