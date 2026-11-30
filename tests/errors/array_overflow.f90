program p
    implicit none
    integer :: x(3)
    x = huge(1)
    print *, sum(x)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: array_overflow.f90:5:18: error: INTEGER overflow
