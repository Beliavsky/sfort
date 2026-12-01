program p
    implicit none
    write (10) 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: io_unformatted_write.f90:3:14: error: unformatted WRITE is not supported yet; give a format such as *
