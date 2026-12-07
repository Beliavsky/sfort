module m
implicit none
contains
pure integer function g(x)
integer, intent(in) :: x
g = x
end function g
simple integer function f(x)
integer, intent(in) :: x
f = g(x)
end function f
end module m
program p
use m
print *, f(1)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: simple_calls_pure.f90:10:5: error: "g" is not simple, so simple function "f" cannot call it
