program p
print *, bessel_j0(1.0d0), bessel_j1(1.0d0), bessel_jn(2, 1.0d0), bessel_y0(1.0d0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_bessel.f90:2:10: error: the intrinsic function "bessel_j0" is not supported yet
