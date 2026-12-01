program p
    implicit none
    character(len=*) :: s
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: char_len_star_local.f90:3:25: error: only a PARAMETER or a dummy argument can have an assumed length (len=*); "s" is neither
