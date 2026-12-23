! -Winteger-division: a constant INTEGER division with a remainder (gfortran
! reports it with -Wall); 6/2 is exact.
program warn_integer_division_constant
  implicit none
  integer :: k, j
  j = 6/2
  k = 1/2
  print *, j, k
end program warn_integer_division_constant
! SFORT-OPTIONS: -Wall
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_integer_division_constant.f90:7:8: warning: INTEGER division truncated to constant 0 [-Winteger-division]
