program p
use, intrinsic :: ieee_exceptions
logical :: f
call ieee_get_flag(ieee_overflow, f)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_ieee_exceptions.f90:2:1: error: intrinsic module "ieee_exceptions" is not supported yet
