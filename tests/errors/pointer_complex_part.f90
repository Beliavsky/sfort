! A pointer to the real or imaginary part of a COMPLEX, z%re or z%im, is
! not supported yet.
program p
    implicit none
    complex, target :: z = (1.0, 2.0)
    real, pointer :: q
    q => z%im
    print *, q
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: pointer_complex_part.f90:7:12: error: a pointer to the real or imaginary part of a COMPLEX (z%re, z%im) is not supported yet
