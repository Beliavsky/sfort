program p
    implicit none
    write (*, "(i0)", advance="maybe") 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: io_advance_bad_value.f90:3:31: error: ADVANCE= must be "YES" or "NO"
