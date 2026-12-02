program p
print *, erf(0.5d0), erfc(0.5d0), gamma(5.0d0), log_gamma(5.0d0), hypot(3.0d0, 4.0d0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_erf_gamma.f90:2:10: error: the intrinsic function "erf" is not supported yet
