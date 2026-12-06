program p
print *, iand(z'ff', 1.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: boz_bit_real.f90:2:10: error: the arguments of IAND must be INTEGER, not REAL(4)
