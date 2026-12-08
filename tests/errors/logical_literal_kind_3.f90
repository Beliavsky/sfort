program p
print *, .true._3
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: logical_literal_kind_3.f90:2:10: error: LOGICAL kind 3 is not supported; sfort has LOGICAL kinds 1, 2, 4 and 8
