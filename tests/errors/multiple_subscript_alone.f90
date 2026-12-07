program p
implicit none
integer :: v(2) = [1, 2]
print *, sum(@v)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: multiple_subscript_alone.f90:4:10: error: "sum" is not an array, so it cannot have a multiple subscript (@)
