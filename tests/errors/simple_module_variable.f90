module m
implicit none
integer :: counter = 0
contains
simple integer function f(x)
integer, intent(in) :: x
f = x + counter
end function f
end module m
program p
use m
print *, f(1)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: simple_module_variable.f90:7:9: error: simple function "f" cannot use "counter", a variable of its host or a module
