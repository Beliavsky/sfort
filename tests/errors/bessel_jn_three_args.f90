program p
    implicit none
    real(8) :: x = 1.5d0
    print *, bessel_jn(0, 2, x)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: bessel_jn_three_args.f90:4:14: error: the three-argument form of BESSEL_JN is not supported yet
