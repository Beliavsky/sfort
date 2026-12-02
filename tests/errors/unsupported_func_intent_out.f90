module m
contains
function f(x) result(r)
  integer, intent(inout) :: x
  integer :: r
  x = x + 1; r = x
end function f
end module m
program p
use m
integer :: k = 1, j
j = f(k)
print *, j, k
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_func_intent_out.f90:4:29: error: dummy argument "x" of function "f" must be INTENT(IN), since a function may not change its arguments
