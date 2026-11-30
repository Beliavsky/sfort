program parameter_from_variable
  implicit none
  integer :: n
  integer, parameter :: m = n + 1
end program parameter_from_variable
! EXPECT-EXIT: 1
! EXPECT-STDERR: parameter_from_variable.f90:4:29: error: "n" is a variable, not a named constant
