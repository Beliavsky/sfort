program p
    implicit none
    real, allocatable :: v(:)
    deallocate (v)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: array_dealloc.f90:4:17: error: array "v" is not allocated
