! gfortran 17 (-fcoarray=single): EVENT_QUERY gives a garbage count after
! EVENT POST. Expected: 1 (ifx gives 1).
program gfortran_event_count
use, intrinsic :: iso_fortran_env, only: event_type
implicit none
type(event_type) :: ev[*]
integer :: c
event post (ev)
call event_query(ev, c)
print *, c
end program gfortran_event_count
