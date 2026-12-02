program p
    implicit none
    real :: x = 1.0
    print *, ishft(x, 1)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: bits_real_argument.f90:4:14: error: the arguments of ISHFT must be INTEGER, not REAL(4)
