program p
    implicit none
    real, allocatable :: v(:)
    v(1:2) = 3.0
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: array_unalloc2.f90:4:5: error: array "v" is not allocated
