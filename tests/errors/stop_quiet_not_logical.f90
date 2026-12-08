program p
stop 1, quiet=1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: stop_quiet_not_logical.f90:2:1: error: QUIET= must be LOGICAL, not INTEGER(4)
