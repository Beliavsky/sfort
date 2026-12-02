module m
type :: pt
  integer :: x = 0
end type pt
end module m
program p
use m
print *, size([pt(1), pt(2)])
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_ctor_outside_assign.f90:8:16: error: a structure constructor such as pt(...) can only be assigned, passed as an argument or printed
