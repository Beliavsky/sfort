program p
    implicit none
    integer :: x(5), y(4)
    y = 2
    x = y + 1
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: array_shape.f90:5:11: error: array shapes do not conform: (5) and (4)
