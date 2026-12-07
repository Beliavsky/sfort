program p
implicit none
integer :: x, v(1) = [1]
x = 1
print *, x(@v)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: multiple_subscript_scalar.f90:5:10: error: "x" is not an array, so it cannot have a multiple subscript (@)
