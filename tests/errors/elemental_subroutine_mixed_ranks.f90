module m
contains
elemental subroutine add(x, y)
  real, intent(inout) :: x
  real, intent(in) :: y
  x = x + y
end subroutine add
end module m
program elemental_subroutine_mixed_ranks
use m
real :: a(2, 2) = 1, b(4) = 2
call add(a, b)
print *, a
end program
! EXPECT-EXIT: 1
! EXPECT-STDERR: elemental_subroutine_mixed_ranks.f90:12:13: error: the array arguments of an ELEMENTAL subroutine must have the same rank, 2, not 1
