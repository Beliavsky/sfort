program p
    implicit none
    integer :: n
    real :: v(n)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: array_varbound.f90:4:15: error: "n" is a variable, not a named constant
