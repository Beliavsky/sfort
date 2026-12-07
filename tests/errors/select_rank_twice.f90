module m
contains
subroutine g(v)
real :: v(:)
end subroutine
subroutine s(x, n)
real, intent(in) :: x(..)
integer :: n
select rank (x)
rank (1)
rank (1)
end select
end subroutine
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: select_rank_twice.f90:11:1: error: RANK (1) is given twice
