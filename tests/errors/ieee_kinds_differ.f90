program p
use, intrinsic :: ieee_arithmetic
implicit none
print *, ieee_max_num(1.0, 1d0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ieee_kinds_differ.f90:4:10: error: the arguments of IEEE_MAX_NUM must have the same kind
