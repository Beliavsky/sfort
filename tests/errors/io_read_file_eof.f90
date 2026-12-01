program p
    implicit none
    integer :: u, k
    open (newunit=u, status="scratch")
    write (u, *) 1
    rewind (u)
    read (u, *) k
    read (u, *) k
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: io_read_file_eof.f90:8:5: error: end of file on unit -10
