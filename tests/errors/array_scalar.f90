program p
    implicit none
    integer :: x(3), s
    x = 1
    s = x
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: array_scalar.f90:5:5: error: cannot assign an array to the scalar "s"
