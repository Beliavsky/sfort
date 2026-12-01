program p
    implicit none
    character(4) :: b
    read (*, "(a)", advance="no", eor=10) b
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: io_read_eor_label.f90:4:35: error: EOR= needs a statement label, which is not supported; use IOSTAT= instead
