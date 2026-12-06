program p
integer :: i = z'ff'
print *, i
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: boz_initializer.f90:2:16: error: a BOZ literal constant can only be a DATA value or an argument of INT, REAL, DBLE, CMPLX, IAND, IOR, IEOR, BGE, BGT, BLE, BLT, DSHIFTL, DSHIFTR or MERGE_BITS
