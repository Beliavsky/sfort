program p
    implicit none
    integer, parameter :: k = 1
    read *, k
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: read_into_parameter.f90:4:13: error: cannot read into PARAMETER "k"
