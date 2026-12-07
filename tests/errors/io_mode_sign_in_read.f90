program p
integer :: i
read (*, '(i3)', sign='plus') i
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: io_mode_sign_in_read.f90:3:18: error: SIGN= is only for output, not READ
