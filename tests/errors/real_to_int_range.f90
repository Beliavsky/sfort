program real_to_int_range
  implicit none
  real :: x
  integer :: n
  x = 1.0e20
  n = x
end program real_to_int_range
! EXPECT-EXIT: 2
! EXPECT-STDERR: real_to_int_range.f90:6:3: error: REAL value is out of range for INTEGER(4)
