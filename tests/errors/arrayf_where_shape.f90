program p
    implicit none
    integer :: v(3), w(4)
    v = 1
    w = 2
    where (v > 0) w = 0
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: arrayf_where_shape.f90:6:19: error: array shapes do not conform: (3) and (4)
