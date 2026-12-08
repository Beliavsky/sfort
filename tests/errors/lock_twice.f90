program p
use, intrinsic :: iso_fortran_env
type(lock_type) :: l[*]
lock (l)
lock (l)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: lock_twice.f90:5:1: error: LOCK of a lock variable that this image has locked already
