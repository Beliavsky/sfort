program p
    implicit none
    integer :: v(3), k
    v = 1
    k = 1
    where (k > 0) v = 2
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: arrayf_where_scalar_mask.f90:6:14: error: a WHERE mask must be an array
