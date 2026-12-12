program int1_overflow
  implicit none
  integer(1) :: a
  a = 100
  a = a + a
  print *, a
end program
! EXPECT-EXIT: 2
! EXPECT-STDERR: int1_overflow.f90:5:9: error: INTEGER overflow
