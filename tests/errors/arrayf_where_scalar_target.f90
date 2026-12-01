program p
    implicit none
    integer :: v(3), k
    v = 1
    where (v > 0) k = 2
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: arrayf_where_scalar_target.f90:5:19: error: a WHERE assignment must be to an array
