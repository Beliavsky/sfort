program undefined_read
  implicit none
  integer :: x, y
  y = x + 1
  print *, y
end program undefined_read
! EXPECT-EXIT: 2
! EXPECT-STDERR: undefined_read.f90:4:9: error: variable "x" is used before it is defined
