program p
    implicit none
    integer :: n = 1
    write (*, 20) n
10  format (i5)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: format_missing_label.f90:4:15: error: no FORMAT statement has the label 20
