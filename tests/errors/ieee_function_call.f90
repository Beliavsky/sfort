program p
use, intrinsic :: ieee_arithmetic
implicit none
call ieee_is_nan(1.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ieee_function_call.f90:4:1: error: IEEE_IS_NAN is a function, not a subroutine
