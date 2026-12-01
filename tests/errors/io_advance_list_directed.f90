program p
    implicit none
    write (*, *, advance="no") 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: io_advance_list_directed.f90:3:26: error: ADVANCE= needs an explicit format, not *
