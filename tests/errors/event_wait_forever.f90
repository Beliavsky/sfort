program p
use, intrinsic :: iso_fortran_env
type(event_type) :: e[*]
event post (e)
event wait (e, until_count=2)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: event_wait_forever.f90:5:1: error: EVENT WAIT for more posts than the event has: on one image, no other image can post it
