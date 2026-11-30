program p
    implicit none
    print '(q5)', 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: format_unknown.f90:3:13: error: invalid format: unknown edit descriptor "q"
