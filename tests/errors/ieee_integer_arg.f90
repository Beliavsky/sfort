program p
use, intrinsic :: ieee_arithmetic
implicit none
print *, ieee_is_nan(1)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ieee_integer_arg.f90:4:10: error: the arguments of IEEE_IS_NAN must be REAL, not INTEGER(4)
