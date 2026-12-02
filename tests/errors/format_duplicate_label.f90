program p
    implicit none
    print 10, 1
10  format (i5)
10  format (i6)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: format_duplicate_label.f90:5:5: error: the label 10 is on another FORMAT statement too
