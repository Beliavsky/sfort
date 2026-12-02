program p
print *, bge(1, -1), bgt(2, 1), ble(1, 1), blt(1, 2)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_bge.f90:2:10: error: the intrinsic function "bge" is not supported yet
