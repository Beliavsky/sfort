program p
    implicit none
    logical :: e
    inquire (10, file="x.txt", exist=e)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: io_inquire_unit_and_file.f90:4:5: error: INQUIRE needs either a unit or FILE=
