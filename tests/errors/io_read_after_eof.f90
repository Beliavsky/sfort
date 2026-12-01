program p
    implicit none
    integer :: u, ios
    character(8) :: b
    open (newunit=u, status="scratch")
    read (u, "(a)", iostat=ios) b
    read (u, "(a)") b
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: io_read_after_eof.f90:7:5: error: Sequential READ or WRITE not allowed after EOF marker, possibly use REWIND or BACKSPACE
