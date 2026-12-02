module m
type :: vec(n)
  integer, len :: n
  real :: v(n)
end type vec
end module m
program p
use m
type(vec(3)) :: a
a%v = 1
print *, a%v
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_pdt.f90:2:12: error: parameterized derived types are not supported yet
