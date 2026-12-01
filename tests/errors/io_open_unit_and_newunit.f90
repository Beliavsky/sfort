program p
    implicit none
    integer :: u
    open (10, newunit=u, file="x.txt")
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: io_open_unit_and_newunit.f90:4:5: error: OPEN cannot have both UNIT= and NEWUNIT=
