program p
    implicit none
    real :: v(10)
    v = 1
    if (v > 0) print *, 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: array_ifarray.f90:5:9: error: the array "v" cannot be used here; a scalar is required
