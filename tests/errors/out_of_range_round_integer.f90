program p
print *, out_of_range(5, 1, .true.)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: out_of_range_round_integer.f90:2:10: error: ROUND is only for a REAL X and an INTEGER MOLD in OUT_OF_RANGE
