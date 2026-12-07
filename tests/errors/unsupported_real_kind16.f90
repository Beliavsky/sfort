program p
real(16) :: x = 2
print *, sqrt(x)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_real_kind16.f90:2:1: error: REAL kind 16 (quadruple precision) is not supported; sfort has REAL kinds 4 and 8
