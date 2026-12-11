program p
    implicit none
    real :: x(5)
    data x(2:6) /5*1.0/
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: data_section_out_of_bounds.f90:4:10: error: subscript 6 of "x" is out of bounds in DATA
