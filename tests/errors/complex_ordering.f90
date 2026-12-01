program p
    implicit none
    complex :: z = (1.0, 2.0)
    print *, z < (2.0, 0.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: complex_ordering.f90:4:16: error: COMPLEX values cannot be compared with <; only == and /= apply
