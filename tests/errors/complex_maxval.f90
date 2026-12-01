program p
    implicit none
    complex :: z(2) = [(1.0, 2.0), (3.0, 4.0)]
    print *, maxval(z)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: complex_maxval.f90:4:21: error: the argument of MAXVAL must be INTEGER or REAL, not COMPLEX(4)
