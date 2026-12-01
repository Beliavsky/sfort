program p
    implicit none
    open (10, file="sfort_x.dat", form="unformatted", status="scratch")
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: io_open_unformatted.f90:3:5: error: only FORM="FORMATTED" files are supported yet
