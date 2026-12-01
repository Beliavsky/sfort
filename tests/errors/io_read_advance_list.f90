program p
    implicit none
    integer :: i
    read (*, *, advance="no") i
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: io_read_advance_list.f90:4:25: error: ADVANCE= needs an explicit format, not *
