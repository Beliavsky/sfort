program p
    implicit none
    print '(i5, f8)', 1, 2.0
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: format_syntax.f90:3:19: error: invalid format: F8 needs a number of digits, as in F8.3
