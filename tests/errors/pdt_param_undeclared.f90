module m
implicit none
type :: vec(n)
   integer :: n
   real :: v(n)
end type
end module m
program p
use m
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: pdt_param_undeclared.f90:3:13: error: type parameter "n" is not declared INTEGER, KIND or INTEGER, LEN in the type
