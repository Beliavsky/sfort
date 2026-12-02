program p
    implicit none
    print 10, 1
10  format (q5)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: format_bad_descriptor.f90:3:13: error: invalid format: unknown edit descriptor "q"
