program p
    implicit none
    open (10, file="x.txt", status="old", status="new")
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: io_open_duplicate_status.f90:3:50: error: OPEN has more than one STATUS= specifier
