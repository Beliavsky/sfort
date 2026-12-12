program int2_conversion_range
  implicit none
  integer :: n
  integer(2) :: h
  n = 40000
  h = n
  print *, h
end program
! EXPECT-EXIT: 2
! EXPECT-STDERR: int2_conversion_range.f90:6:3: error: INTEGER value 40000 does not fit in INTEGER(2)
