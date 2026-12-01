program p
    implicit none
    integer :: k
    read (7, *) k
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: read_unit_seven.f90:4:11: error: only unit 5 (input_unit) is supported for READ yet; files are not
