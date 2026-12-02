module m
use, intrinsic :: iso_c_binding
contains
function twice(x) bind(c, name='twice') result(r)
  real(c_double), value :: x
  real(c_double) :: r
  r = 2*x
end function twice
end module m
program p
use m
print *, twice(1.5d0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_bind_c_proc.f90:4:19: error: BIND(C) is not supported yet
