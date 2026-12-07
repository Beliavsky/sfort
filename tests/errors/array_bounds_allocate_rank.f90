program p
implicit none
real, allocatable :: a(:,:)
allocate (a([1, 1, 1]:[2, 2, 2]))
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: array_bounds_allocate_rank.f90:4:13: error: the array bounds give 3 dimensions where "a" has 2
