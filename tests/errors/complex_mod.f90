program p
    implicit none
    complex :: z = (1.0, 2.0)
    print *, mod(z, z)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: complex_mod.f90:4:14: error: the arguments of MOD cannot be COMPLEX
