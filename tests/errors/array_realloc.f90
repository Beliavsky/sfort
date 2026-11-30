program p
    implicit none
    real, allocatable :: v(:)
    allocate (v(3))
    allocate (v(4))
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: array_realloc.f90:5:15: error: array "v" is already allocated
