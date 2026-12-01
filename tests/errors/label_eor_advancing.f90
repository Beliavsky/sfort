program p
    implicit none
    character(4) :: b
    read (*, "(a)", eor=10) b
10  continue
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: label_eor_advancing.f90:4:5: error: EOR= needs ADVANCE="NO"
