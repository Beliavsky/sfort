program literal_too_big
  implicit none
  integer(8) :: n
  n = 3000000000
end program literal_too_big
! EXPECT-EXIT: 1
! EXPECT-STDERR: literal_too_big.f90:4:7: error: INTEGER literal 3000000000 is too large for INTEGER(4); use an _8 kind suffix
