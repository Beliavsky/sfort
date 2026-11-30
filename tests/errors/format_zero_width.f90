program p
    implicit none
    print '(e0.3)', 1.0
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: format_zero_width.f90:3:17: error: invalid format: the width of E cannot be zero
