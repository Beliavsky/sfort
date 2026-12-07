program p
implicit none
real, dimension(:), rank(1), allocatable :: a
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: rank_clause_dimension.f90:3:25: error: DIMENSION and RANK cannot both be given
