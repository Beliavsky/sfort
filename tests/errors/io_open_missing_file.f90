program p
    implicit none
    open (10, file="sfort_missing_file.txt", status="old")
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: io_open_missing_file.f90:3:5: error: Cannot open file 'sfort_missing_file.txt': No such file or directory
