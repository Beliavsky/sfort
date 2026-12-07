module m
contains
subroutine g(v)
real :: v(:)
end subroutine
subroutine s(x, n)
real, intent(in) :: x(..)
integer :: n
print *, x(1)
end subroutine
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: assumed_rank_subscript.f90:9:10: error: assumed-rank array "x" cannot be subscripted; use SELECT RANK
