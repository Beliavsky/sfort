program p
use, intrinsic :: ieee_arithmetic
implicit none
type(ieee_class_type) :: c
c = 3
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ieee_class_assign_int.f90:5:1: error: cannot convert INTEGER(4) to TYPE(ieee_class_type)
