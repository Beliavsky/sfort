program p
    implicit none
    print '(i5', 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: format_unclosed.f90:3:15: error: invalid format: the format has no closing ")"
