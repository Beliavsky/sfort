program p
    implicit none
    integer :: i
    do i = 1, 2
        read *, i
    end do
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: read_do_variable.f90:5:17: error: cannot read into DO variable "i" inside its loop
