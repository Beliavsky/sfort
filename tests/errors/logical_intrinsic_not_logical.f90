program p
print *, logical(1, 1)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: logical_intrinsic_not_logical.f90:2:10: error: the L argument of LOGICAL must be LOGICAL, not INTEGER(4)
