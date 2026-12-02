module m
real, target :: t(3) = [1., 2., 3.]
contains
function g() result(r)
  real, pointer :: r(:)
  r => t
end function g
end module m
program p
use m
print *, g()
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_ptr_func.f90:5:20: error: pointer function results are not supported yet
