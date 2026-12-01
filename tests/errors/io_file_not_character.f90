program p
    implicit none
    open (10, file=3)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: io_file_not_character.f90:3:20: error: FILE= must be a CHARACTER scalar
