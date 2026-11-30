program missing_end_do
  implicit none
  integer :: i
  do i = 1, 3
     print *, i
end program missing_end_do
! EXPECT-EXIT: 1
! EXPECT-STDERR: missing_end_do.f90:4:3: error: this DO has no matching END DO
