! -Wprecision-loss: a constant expression of default REALs, its value in
! REAL(4) not that of the expression; and in an initializer.
program warn_precision_loss_expr
  implicit none
  real(8) :: third = 1.0/3.0
  print *, third
end program warn_precision_loss_expr
! SFORT-OPTIONS: -Wprecision-loss
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_precision_loss_expr.f90:5:25: warning: default REAL constant expression is 0.333333343267441 as REAL(8), not 0.333333333333333: write its constants with the kind [-Wprecision-loss]
