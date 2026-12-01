program p
    implicit none
    write (*, *, err=10) 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: io_write_err_label.f90:3:18: error: ERR= needs a statement label, which is not supported; use IOSTAT= instead
