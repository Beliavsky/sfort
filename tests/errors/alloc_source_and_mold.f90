program p
real, allocatable :: a(:)
allocate (a, source=[1.0], mold=[2.0])
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: alloc_source_and_mold.f90:3:11: error: ALLOCATE cannot have both SOURCE= and MOLD=
