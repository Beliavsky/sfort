program p
    implicit none
    integer, parameter :: n = 3
    print *, [(n, n = 1, 2)]
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: array_implied_param.f90:4:19: error: PARAMETER "n" cannot be an implied-DO variable
