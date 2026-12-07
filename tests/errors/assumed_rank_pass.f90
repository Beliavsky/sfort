module m
contains
subroutine g(v)
real :: v(:)
end subroutine
subroutine s(x, n)
real, intent(in) :: x(..)
integer :: n
call g(x)
end subroutine
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: assumed_rank_pass.f90:9:8: error: an assumed-rank array can only be passed to an assumed-rank dummy; use SELECT RANK
