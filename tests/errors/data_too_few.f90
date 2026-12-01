program p
    implicit none
    integer :: a(3)
    data a /1, 2/
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: data_too_few.f90:4:10: error: DATA has fewer values than variables
