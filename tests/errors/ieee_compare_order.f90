program p
use, intrinsic :: ieee_arithmetic
implicit none
print *, ieee_class(1.0) < ieee_positive_inf
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ieee_compare_order.f90:4:26: error: values of TYPE(ieee_class_type) can only be compared with == and /=
