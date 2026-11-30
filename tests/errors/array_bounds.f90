program p
    implicit none
    integer :: x(10), i
    x = 0
    i = 11
    print *, x(i)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: array_bounds.f90:6:14: error: index 11 is outside the bounds 1:10 of array "x"
