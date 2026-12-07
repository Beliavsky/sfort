module m
contains
subroutine g(v)
real :: v(:)
end subroutine
subroutine s(x, n)
real, intent(in) :: x(..)
integer :: n
x = 0
end subroutine
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: assumed_rank_assign.f90:9:1: error: assumed-rank array "x" can only be used in an inquiry (RANK, SIZE, SHAPE, ...), as an argument or in SELECT RANK
