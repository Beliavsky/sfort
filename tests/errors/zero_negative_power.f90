program zero_negative_power
  implicit none
  integer :: i, n
  i = 0
  n = -1
  print *, i ** n
end program zero_negative_power
! EXPECT-EXIT: 2
! EXPECT-STDERR: zero_negative_power.f90:6:14: error: zero raised to a negative power
