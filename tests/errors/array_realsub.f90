program p
    implicit none
    real :: v(10)
    v = 1
    print *, v(2.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: array_realsub.f90:5:16: error: array subscripts must be INTEGER, not REAL(4)
