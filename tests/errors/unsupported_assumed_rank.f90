module m
contains
subroutine s(x)
  real, intent(in) :: x(..)
  print *, rank(x)
end subroutine s
end module m
program p
use m
real :: a(2, 3) = 0
call s(a)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_assumed_rank.f90:4:25: error: assumed-rank arrays, declared with (..), are not supported yet
