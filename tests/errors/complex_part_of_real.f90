program p
implicit none
real :: x
x = 1.0
print *, x%re
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: complex_part_of_real.f90:5:12: error: only a variable of derived type has components, such as "%re"
