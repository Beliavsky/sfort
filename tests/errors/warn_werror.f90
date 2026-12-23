! -Werror makes the warnings errors: sfort reports them and stops before
! running the program.
program warn_werror
  implicit none
  integer :: k
  k = 1/2
  print *, k
end program warn_werror
! SFORT-OPTIONS: -Wall -Werror
! EXPECT-EXIT: 1
! EXPECT-STDERR: warn_werror.f90:6:8: error: INTEGER division truncated to constant 0 [-Werror=integer-division]
