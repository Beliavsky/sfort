program undeclared
  implicit none
  integer :: n
  n = 1
  total = n + 1
end program undeclared
! EXPECT-EXIT: 1
! EXPECT-STDERR: undeclared.f90:5:3: error: undeclared variable "total"
