program p
use, intrinsic :: ieee_arithmetic
implicit none
print *, ieee_class(1.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ieee_class_output.f90:4:10: error: a value of TYPE(ieee_class_type) cannot be an output item
