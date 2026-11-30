program p
    implicit none
    print 'i5', 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: format_string_in_parens.f90:3:12: error: invalid format: a format must start with "("
