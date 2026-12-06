program p
print *, f(1)
contains
pure integer function f(x)
integer, intent(in) :: x
integer, volatile :: y
y = x
f = y
end function f
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: volatile_pure_local.f90:6:22: error: "y" cannot be VOLATILE in a PURE or ELEMENTAL procedure
