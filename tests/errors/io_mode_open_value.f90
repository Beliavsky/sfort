program p
integer :: u
open (newunit=u, file='x.tmp', sign='always')
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: io_mode_open_value.f90:3:37: error: SIGN="always" is not one of PLUS SUPPRESS PROCESSOR_DEFINED
