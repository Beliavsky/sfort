program p
use, intrinsic :: iso_fortran_env
implicit none
real, rank(int32), allocatable :: a
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: rank_clause_unknown.f90:4:12: error: RANK needs an INTEGER literal, or a named constant with a literal value in this unit or a host
