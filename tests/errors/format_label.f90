program p
    implicit none
    print 10, 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: format_label.f90:3:11: error: no FORMAT statement has the label 10
