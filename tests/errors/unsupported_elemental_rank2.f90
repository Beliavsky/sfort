module m
contains
elemental subroutine dbl(x)
  real, intent(inout) :: x
  x = 2*x
end subroutine dbl
end module m
program p
use m
real :: a(2, 2) = 1
call dbl(a)
print *, a
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_elemental_rank2.f90:11:10: error: array arguments of ELEMENTAL subroutines of rank above 1 are not supported yet
