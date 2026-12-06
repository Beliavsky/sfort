program p
use, intrinsic :: ieee_arithmetic
implicit none
print *, int(ieee_up)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ieee_class_int.f90:4:10: error: a value of TYPE(ieee_round_type) cannot be an argument of INT
