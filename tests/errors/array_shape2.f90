program p
    implicit none
    integer :: x(5), y(4)
    x = 1
    y = 2
    print *, x + y
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: array_shape2.f90:6:16: error: array shapes do not conform: (5) and (4)
