program p
    implicit none
    print '("x")', 1
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: format_no_data.f90:3:20: error: the format ("x") has no edit descriptor for output item 1
