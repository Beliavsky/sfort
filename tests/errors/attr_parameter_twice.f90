program p
    implicit none
    integer :: n = 2
    parameter (n = 3)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: attr_parameter_twice.f90:4:16: error: "n" already has a value
