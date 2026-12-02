program p
use, intrinsic :: ieee_arithmetic
real :: x
x = ieee_value(x, ieee_quiet_nan)
print *, ieee_is_nan(x)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_ieee.f90:2:1: error: intrinsic module "ieee_arithmetic" is not supported; only ISO_FORTRAN_ENV is
