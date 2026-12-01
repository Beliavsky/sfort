program p
    implicit none
    integer :: u
    character(8) :: b
    open (newunit=u, status="scratch")
    write (u, "(a)") "abc"
    rewind (u)
    read (u, "(a)", advance="no") b
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: io_read_eor.f90:8:5: error: end of record on unit -10
