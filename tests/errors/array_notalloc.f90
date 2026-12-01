program p
    implicit none
    real :: v(10)
    allocate (v(5))
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: array_notalloc.f90:4:15: error: "v" is not an ALLOCATABLE array or a pointer
