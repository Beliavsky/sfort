program p
    implicit none
    integer :: a, b
    read *, a, b
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: read_eof.f90:4:5: error: end of file on standard input
