program p
    implicit none
    complex :: z = (1.0, 2.0)
    print *, max(z, z)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: complex_max.f90:4:14: error: the arguments of MAX cannot be COMPLEX
