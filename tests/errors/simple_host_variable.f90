program p
implicit none
integer :: k = 3
print *, f(1)
contains
simple integer function f(x)
integer, intent(in) :: x
f = x * k
end function f
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: simple_host_variable.f90:8:9: error: simple function "f" cannot use "k", a variable of its host or a module
