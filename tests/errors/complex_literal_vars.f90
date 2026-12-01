program p
    implicit none
    real :: x = 1.0, y = 2.0
    complex :: z
    z = (x, y)
    print *, z
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: complex_literal_vars.f90:5:9: error: the parts of a COMPLEX constant (re, im) must be constants; use CMPLX(x, y) for other values
