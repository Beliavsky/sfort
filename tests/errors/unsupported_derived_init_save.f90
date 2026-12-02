module m
type :: t
  integer :: i = 0
  real :: x = 0
end type t
type(t), save :: s = t(1, 2.)
end module m
program p
use m
print *, s
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_derived_init_save.f90:6:18: error: initializing a derived-type variable in its declaration is not supported yet; assign it in the executable part
