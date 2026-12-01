program p
    implicit none
    character(4) :: b, s = "abcd"
    read (s, "(a)", advance="no") b
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: io_read_advance_internal.f90:4:29: error: ADVANCE= is not allowed in an internal READ
