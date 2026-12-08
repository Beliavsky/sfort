program logical_to_integer
  implicit none
  integer :: n
  n = .true.
end program logical_to_integer
! EXPECT-EXIT: 1
! EXPECT-STDERR: logical_to_integer.f90:4:3: error: cannot assign a LOGICAL(4) value to INTEGER(4) "n"
