program assign_parameter
  implicit none
  integer, parameter :: n = 10
  n = 11
end program assign_parameter
! EXPECT-EXIT: 1
! EXPECT-STDERR: assign_parameter.f90:4:3: error: cannot assign to PARAMETER "n"
