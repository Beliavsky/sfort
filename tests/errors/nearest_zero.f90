program p
    implicit none
    real :: x = 1.0, s = 0.0
    print *, nearest(x, s)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: nearest_zero.f90:4:14: error: the S argument of NEAREST must not be zero
