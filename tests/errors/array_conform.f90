program p
    implicit none
    integer :: x(3), m(2, 2)
    x = 1
    m = 2
    print *, x + m
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: array_conform.f90:6:16: error: the operands are arrays of rank 1 and 2, which do not conform
