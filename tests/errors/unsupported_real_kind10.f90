program p
real(10) :: x = 2
print *, sqrt(x)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_real_kind10.f90:2:1: error: REAL kind 10 is not supported (use 4 or 8)
