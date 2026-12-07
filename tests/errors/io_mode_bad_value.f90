program p
write (*, '(f5.1)', decimal='dot') 1.5
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: io_mode_bad_value.f90:2:29: error: DECIMAL="dot" is not one of POINT COMMA
