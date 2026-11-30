program p
    implicit none
    print '(i5)', 'text'
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: format_type_string.f90:3:19: error: the format gives I5 for output item 1, which is CHARACTER
