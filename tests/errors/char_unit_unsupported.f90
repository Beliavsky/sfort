program p
    implicit none
    write (7, *) 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: char_unit_unsupported.f90:3:12: error: only units 6 (output_unit) and 0 (error_unit) are supported yet; files are not
