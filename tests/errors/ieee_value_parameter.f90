program p
use, intrinsic :: ieee_arithmetic
implicit none
real, parameter :: nan = ieee_value(1.0, ieee_quiet_nan)
print *, nan
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ieee_value_parameter.f90:4:26: error: IEEE_VALUE cannot be used in a constant expression
