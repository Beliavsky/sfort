program p
    implicit none
    integer :: n
    parameter (n = 1)
    n = 2
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: attr_assign_parameter.f90:5:5: error: cannot assign to PARAMETER "n"
