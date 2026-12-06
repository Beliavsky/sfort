program p
use, intrinsic :: ieee_arithmetic
implicit none
call ieee_set_rounding_mode(ieee_up)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_ieee_rounding_mode.f90:4:1: error: IEEE_SET_ROUNDING_MODE is not supported yet
