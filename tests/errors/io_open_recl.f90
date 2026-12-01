program p
    implicit none
    open (10, file="x.txt", recl=100)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: io_open_recl.f90:3:34: error: RECL= is not supported in OPEN yet
