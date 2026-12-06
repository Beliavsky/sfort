program p
integer, allocatable :: k
allocate (k)
allocate (k)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: alloc_scalar_twice.f90:4:11: error: variable "k" is already allocated
