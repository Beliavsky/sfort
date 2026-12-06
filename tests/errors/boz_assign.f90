program p
integer :: i
i = z'ff'
print *, i
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: boz_assign.f90:3:5: error: a BOZ literal constant can only be a DATA value or an argument of INT, REAL, DBLE, CMPLX, IAND, IOR, IEOR, BGE, BGT, BLE, BLT, DSHIFTL, DSHIFTR or MERGE_BITS
