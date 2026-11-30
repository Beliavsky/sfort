program missing_end_if
  implicit none
  integer :: i
  i = 1
  if (i > 0) then
     print *, i
end program missing_end_if
! EXPECT-EXIT: 1
! EXPECT-STDERR: missing_end_if.f90:5:3: error: this IF has no matching END IF
