program p
    implicit none
    integer :: k, u
    open (newunit=u, status="scratch")
    write (u, *) "x"
    rewind (u)
    read (u, *, end=10) k
10  continue
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: label_read_err_unhandled.f90:7:5: error: bad INTEGER value "x" for input item 1
