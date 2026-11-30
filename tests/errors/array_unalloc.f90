program p
    implicit none
    real, allocatable :: v(:)
    print *, v(1)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: array_unalloc.f90:4:14: error: array "v" is not allocated
