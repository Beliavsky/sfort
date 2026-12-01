program p
    implicit none
    write (*, *, err=10) 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: io_write_err_label.f90:3:5: error: no statement has the label 10
