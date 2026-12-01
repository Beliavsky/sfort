program p
    implicit none
    print *, index('abc', 2)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: char_index_type.f90:3:14: error: the arguments of INDEX must be CHARACTER
