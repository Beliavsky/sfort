program p
real, allocatable :: a(:)
allocate (a, mold=1.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: alloc_mold_rank.f90:3:11: error: SOURCE= or MOLD= for the array "a" must have its rank, when no bounds are given
