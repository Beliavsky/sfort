program p
    implicit none
    integer :: a, b
    data a, b /1, 2, 3/
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: data_too_many.f90:4:22: error: DATA has more values than variables
