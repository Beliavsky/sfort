module m
contains
subroutine g(v)
real :: v(:)
end subroutine
subroutine s(x, n)
real, intent(in) :: x(..)
integer :: n
select rank (n)
end select
end subroutine
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: select_rank_selector.f90:9:14: error: the selector of SELECT RANK must be an assumed-rank array
