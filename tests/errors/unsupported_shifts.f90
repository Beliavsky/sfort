program p
print *, shiftl(1, 3), shiftr(16, 2), shifta(-16, 2), maskl(3), maskr(3), merge_bits(12, 10, 6)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_shifts.f90:2:10: error: the intrinsic function "shiftl" is not supported yet
