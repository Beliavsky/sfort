program p
use, intrinsic :: iso_fortran_env
type(lock_type) :: l[*]
lock (l)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: coarray_lock.f90:3:1: error: LOCK_TYPE (coarray locks, events and teams) is not supported yet
