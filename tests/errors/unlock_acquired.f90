program p
use, intrinsic :: iso_fortran_env
type(lock_type) :: l[*]
logical :: g
unlock (l, acquired_lock=g)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unlock_acquired.f90:5:1: error: ACQUIRED_LOCK= is only for LOCK
