! -Winteger-division: an INTEGER quotient converted to REAL truncates
! first; real(n)/m is not reported.
program warn_integer_division
  implicit none
  integer :: n, m
  real :: r, q
  n = 7
  m = 2
  q = real(n)/m
  r = n/m
  print *, r, q
end program warn_integer_division
! SFORT-OPTIONS: -Winteger-division
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_integer_division.f90:10:8: warning: INTEGER division: the quotient is truncated before its conversion to REAL(4) [-Winteger-division]
