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
x(1) = 2
end select
end subroutine
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: select_rank_intent_in.f90:11:1: error: cannot assign to INTENT(IN) argument "x"
