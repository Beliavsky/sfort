program p
integer :: u
logical :: ex, op
character(20) :: act, fm
open (newunit=u, file='q.txt', status='replace')
inquire (unit=u, exist=ex, opened=op, action=act, form=fm)
close (u, status='delete')
print *, ex, op, trim(act), ' ', trim(fm)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_inquire_more.f90:6:46: error: ACTION= is not supported in INQUIRE yet
