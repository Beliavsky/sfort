program p
print *, asinh(1.0d0), acosh(2.0d0), atanh(0.5d0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_inv_hyperbolic.f90:2:10: error: the intrinsic function "asinh" is not supported yet
