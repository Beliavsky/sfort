program p
use, intrinsic :: ieee_arithmetic
implicit none
type(ieee_class_type) :: c
c = ieee_class_type(1)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ieee_class_constructor.f90:5:5: error: ieee_class_type has no public constructor; its values are the named constants of IEEE_ARITHMETIC
