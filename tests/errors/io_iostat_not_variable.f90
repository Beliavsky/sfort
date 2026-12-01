program p
    implicit none
    integer :: k(2)
    open (10, file="x.txt", status="scratch", iostat=k(1))
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: io_iostat_not_variable.f90:4:54: error: IOSTAT= into an array element or a component is not supported yet; use a scalar variable
