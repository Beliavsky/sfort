program division_by_zero
  implicit none
  integer :: i, j
  j = 0
  i = 10 / j
end program division_by_zero
! EXPECT-EXIT: 2
! EXPECT-STDERR: division_by_zero.f90:5:10: error: integer division by zero
