program p
    implicit none
    complex :: z = (1.0, 1.0)
    print *, asinh(z)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: asinh_complex.f90:4:14: error: COMPLEX arguments of ASINH are not supported yet
