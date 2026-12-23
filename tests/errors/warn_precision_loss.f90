! -Wprecision-loss: a default REAL constant that is not exact, widened to
! REAL(8); 0.5 and 0.25 are exact, and 0.1d0 has the kind.
program warn_precision_loss
  implicit none
  integer, parameter :: dp = kind(1.0d0)
  real(dp) :: x, y
  x = 0.5 + 0.25
  y = 0.1d0
  y = x*0.1
  print *, x, y
end program warn_precision_loss
! SFORT-OPTIONS: -Wprecision-loss
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_precision_loss.f90:9:9: warning: default REAL constant 0.1 is 0.100000001490116 as REAL(8): write it with the kind, as 0.1d0 [-Wprecision-loss]
