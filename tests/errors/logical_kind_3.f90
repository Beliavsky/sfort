program p
logical(3) :: b
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: logical_kind_3.f90:2:1: error: LOGICAL kind 3 is not supported; sfort has LOGICAL kinds 1, 2, 4 and 8
