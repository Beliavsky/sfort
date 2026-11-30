program p
    implicit none
    integer, parameter :: p(2) = [1, 2]
    p(1) = 3
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: array_param.f90:4:5: error: cannot assign to PARAMETER "p"
