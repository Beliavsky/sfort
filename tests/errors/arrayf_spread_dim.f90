program p
    implicit none
    integer :: k
    k = 3
    print *, spread([1, 2], k, 2)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: arrayf_spread_dim.f90:5:14: error: DIM=3 is out of range for SPREAD of an array of rank 1
