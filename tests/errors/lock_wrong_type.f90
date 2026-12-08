program p
use, intrinsic :: iso_fortran_env
type(event_type) :: e[*]
lock (e)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: lock_wrong_type.f90:4:7: error: this must be a variable of type LOCK_TYPE, not type(event_type)
