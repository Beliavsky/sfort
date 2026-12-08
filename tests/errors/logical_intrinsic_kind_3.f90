program p
print *, logical(.true., 3)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: logical_intrinsic_kind_3.f90:2:10: error: LOGICAL kind 3 is not supported; sfort has LOGICAL kinds 1, 2, 4 and 8
