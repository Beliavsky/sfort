program p
print *, iabs(-3), float(2), dsqrt(4d0), amod(7.0, 2.0), isign(3, -1), max0(1, 2), dabs(-1d0), alog(1.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_specific_names.f90:2:10: error: the intrinsic function "iabs" is not supported yet
