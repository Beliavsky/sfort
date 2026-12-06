program p
integer, allocatable :: k
allocate (real :: k)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: alloc_typed_mismatch.f90:3:19: error: the type-spec REAL(4) of ALLOCATE is not the type of "k", INTEGER(4)
