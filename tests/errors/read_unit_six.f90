program p
    implicit none
    integer :: k
    read (6, *) k
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: read_unit_six.f90:4:11: error: cannot read from unit 6, which is for output
