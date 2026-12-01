program p
    implicit none
    close (6)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: io_close_preconnected.f90:3:5: error: cannot close unit 6, which is preconnected
