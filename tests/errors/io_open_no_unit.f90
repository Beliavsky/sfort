program p
    implicit none
    open (file="x.txt")
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: io_open_no_unit.f90:3:5: error: OPEN needs a unit or NEWUNIT=
