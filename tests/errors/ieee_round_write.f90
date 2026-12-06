program p
use, intrinsic :: ieee_arithmetic
implicit none
write (*, "(i3)") ieee_nearest
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ieee_round_write.f90:4:19: error: a value of TYPE(ieee_round_type) cannot be an output item
