program p
use, intrinsic :: ieee_arithmetic, only: ieee_class, ieee_class_type, ieee_quiet_nan
implicit none
print *, ieee_class(1.0) == ieee_quiet_nan
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ieee_only_operator.f90:4:26: error: OPERATOR(==) of IEEE_ARITHMETIC is not accessible; add it to the ONLY list
