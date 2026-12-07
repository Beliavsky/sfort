program p
write (*, '(i3)', blank='zero') 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: io_mode_blank_in_write.f90:2:19: error: BLANK= is only for input, not WRITE
