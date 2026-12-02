module m
type :: t
  integer :: i = 0
  real :: x = 0
end type t
type(t), parameter :: zero = t(0, 0.)
type(t), save :: s = t(1, 2.)
end module m
program p
use m
print *, zero, s
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_derived_param.f90:6:1: error: PARAMETERs of derived type are not supported yet
