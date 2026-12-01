program p
    implicit none
    character(kind=4) :: s
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: char_kind_unsupported.f90:3:5: error: CHARACTER kind 4 is not supported (use 1)
