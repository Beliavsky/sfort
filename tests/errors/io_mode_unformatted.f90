program p
integer :: u
open (newunit=u, file='x.tmp', form='unformatted', status='scratch')
write (u, decimal='comma') 1.5
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: io_mode_unformatted.f90:4:1: error: DECIMAL=, SIGN= and the other modes are only for formatted output
