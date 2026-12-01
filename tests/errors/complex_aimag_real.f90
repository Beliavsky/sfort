program p
    implicit none
    print *, aimag(1.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: complex_aimag_real.f90:3:14: error: the argument of AIMAG must be COMPLEX, not REAL(4)
