program p
    implicit none
    integer :: k
    read (*, *, end=10) k
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: read_end_label.f90:4:17: error: END= needs a statement label, which is not supported; use IOSTAT= instead
