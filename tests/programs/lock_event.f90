! LOCK and UNLOCK (F2008) and EVENT POST, EVENT WAIT and EVENT_QUERY (F2018) on
! one image: STAT_LOCKED for a lock this image holds, STAT_UNLOCKED for one
! not locked, ACQUIRED_LOCK, coindexed and array lock variables, UNTIL_COUNT
! (at least 1). gfortran 17 -fcoarray=single gets these wrong (its locks do
! nothing and its event counts are garbage); ifx gives lock_event.out.
! BACKEND-SKIP: gfortran -fcoarray=single does not implement locks and events
program lock_event
use, intrinsic :: iso_fortran_env, only: lock_type, event_type, stat_locked, stat_unlocked
implicit none
type(lock_type) :: lk[*], locks(2)[*]
type(event_type) :: ev[*]
integer :: st, c, k
logical :: got
lock (lk)
print *, 'locked'
lock (lk, stat=st)
print *, st == stat_locked
unlock (lk)
unlock (lk, stat=st)
print *, st == stat_unlocked
lock (lk, acquired_lock=got)
print *, got
unlock (lk[1])
lock (locks(2))
unlock (locks(2), stat=st)
print *, st
do k = 1, 3
   event post (ev)
end do
call event_query(ev, c)
print *, c
event wait (ev)
call event_query(ev, c, st)
print *, c, st
event wait (ev, until_count=2)
call event_query(event=ev, count=c)
print *, c
event post (ev[this_image()], stat=st)
event wait (ev, until_count=0)
call event_query(ev, c)
print *, c, st
end program lock_event
