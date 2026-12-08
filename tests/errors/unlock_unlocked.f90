program p
use, intrinsic :: iso_fortran_env
type(lock_type) :: l[*]
unlock (l)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: unlock_unlocked.f90:4:1: error: UNLOCK of a lock variable that is not locked
