! gfortran 17 (-fcoarray=single): LOCK of a lock this image already holds
! must be the error condition STAT_LOCKED. Expected: T (ifx gives T).
program gfortran_lock_twice
use, intrinsic :: iso_fortran_env, only: lock_type, stat_locked
implicit none
type(lock_type) :: lk[*]
integer :: st
lock (lk)
lock (lk, stat=st)
print *, st == stat_locked
end program gfortran_lock_twice
