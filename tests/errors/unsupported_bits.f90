program p
print *, btest(5, 0), iand(12, 10), ior(12, 10), ieor(12, 10), not(0), ibset(0, 3), ibclr(15, 0), ibits(14, 1, 3), ishft(1, 4)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_bits.f90:2:10: error: the intrinsic function "btest" is not supported yet
