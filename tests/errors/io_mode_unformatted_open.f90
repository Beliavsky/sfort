program p
integer :: u
open (newunit=u, form='unformatted', status='scratch', pad='no')
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: io_mode_unformatted_open.f90:3:1: error: PAD= is only for a formatted file
