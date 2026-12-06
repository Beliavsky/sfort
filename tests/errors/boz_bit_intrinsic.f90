program p
print *, ishft(z'ff', 1)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: boz_bit_intrinsic.f90:2:16: error: a BOZ literal constant can only be a DATA value or an argument of INT, REAL, DBLE, CMPLX, IAND, IOR, IEOR, BGE, BGT, BLE, BLT, DSHIFTL, DSHIFTR or MERGE_BITS
