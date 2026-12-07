program p
implicit none
real, rank(16), allocatable :: a
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: rank_clause_too_big.f90:3:12: error: the rank in RANK must be from 0 to 15
