program p
print *, z'ff'
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: boz_output.f90:2:10: error: a BOZ literal constant can only be a DATA value or an argument of INT, REAL, DBLE, CMPLX, IAND, IOR, IEOR, BGE, BGT, BLE, BLT, DSHIFTL, DSHIFTR or MERGE_BITS
