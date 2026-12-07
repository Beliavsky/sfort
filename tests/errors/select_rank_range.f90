module m
contains
subroutine g(v)
real :: v(:)
end subroutine
subroutine s(x, n)
real, intent(in) :: x(..)
integer :: n
select rank (x)
rank (16)
end select
end subroutine
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: select_rank_range.f90:10:7: error: a RANK value must be from 0 to 15
