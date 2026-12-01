program p
    implicit none
    integer :: e
    inquire (file="x.txt", exist=e)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: io_exist_not_logical.f90:4:34: error: EXIST= needs a LOGICAL variable
