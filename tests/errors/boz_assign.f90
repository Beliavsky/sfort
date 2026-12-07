program p
logical :: l
l = z'ff'
print *, l
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: boz_assign.f90:3:5: error: a BOZ literal constant can only be a DATA value, the value assigned to or initializing an INTEGER or REAL entity, an item of an INTEGER or REAL array constructor, or an argument of INT, REAL, DBLE, CMPLX, IAND, IOR, IEOR, BGE, BGT, BLE, BLT, DSHIFTL, DSHIFTR or MERGE_BITS
