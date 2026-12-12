program int1_literal_too_large
  implicit none
  integer(1) :: a
  a = 200_1
  print *, a
end program
! EXPECT-EXIT: 1
! EXPECT-STDERR: int1_literal_too_large.f90:4:7: error: INTEGER literal 200 is too large for INTEGER(1)
