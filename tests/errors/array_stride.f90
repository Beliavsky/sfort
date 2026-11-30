program p
    implicit none
    integer :: x(3), s
    x = 1
    s = 0
    print *, x(1:3:s)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: array_stride.f90:6:14: error: the stride of an array section is zero
