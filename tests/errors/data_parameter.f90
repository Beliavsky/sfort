program p
    implicit none
    integer, parameter :: n = 1
    data n /2/
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: data_parameter.f90:4:10: error: cannot give PARAMETER "n" a value with DATA
