program p
use, intrinsic :: ieee_arithmetic
implicit none
print *, ieee_value(1.0, 1)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ieee_value_class_arg.f90:4:10: error: the CLASS argument of IEEE_VALUE must be TYPE(ieee_class_type), not INTEGER(4)
