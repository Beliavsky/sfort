program p
    implicit none
    go to 10
10  format (i5)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: format_goto.f90:3:5: error: no statement has the label 10
