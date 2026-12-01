program p
    implicit none
    integer :: a(3)
    data a(4) /1/
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: data_out_of_bounds.f90:4:10: error: subscript 4 of "a" is out of bounds in DATA
