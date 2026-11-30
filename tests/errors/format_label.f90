program p
    implicit none
    print 10, 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: format_label.f90:3:11: error: FORMAT statements are not supported yet; give the format as a string, as in print "(f8.3)", x
