program p
    implicit none
    character(len=8) :: s
    write (s) 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unformatted_internal.f90:4:5: error: an internal WRITE needs a format
