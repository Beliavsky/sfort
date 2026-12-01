program p
    implicit none
    integer :: n
    character(4) :: b
    read (*, "(a)", size=n) b
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: io_read_size_advancing.f90:5:26: error: SIZE= needs ADVANCE="NO"
