program p
use, intrinsic :: ieee_arithmetic
implicit none
select case (ieee_class(1.0))
case (ieee_quiet_nan)
end select
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ieee_class_select.f90:4:1: error: a value of TYPE(ieee_class_type) cannot be a SELECT CASE expression
