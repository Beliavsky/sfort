program p
    implicit none
    print 10, 'text'
10  format (i5)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: format_item_type.f90:3:15: error: the format gives I5 for output item 1, which is CHARACTER
