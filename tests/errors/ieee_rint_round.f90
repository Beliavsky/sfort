program p
use, intrinsic :: ieee_arithmetic
implicit none
print *, ieee_rint(2.5, ieee_up)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ieee_rint_round.f90:4:10: error: the ROUND argument of IEEE_RINT is not supported
