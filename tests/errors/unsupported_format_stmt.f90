program p
integer :: n = 3
write (*, 10) n
10 format ('n = ', i0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_format_stmt.f90:3:11: error: FORMAT statements are not supported yet; give the format as a string, as in print "(f8.3)", x
