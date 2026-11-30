program p
    implicit none
    integer :: x(5)
    x = 1
    print *, x(3:6)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: array_section.f90:5:14: error: index 6 is outside the bounds 1:5 of array "x"
