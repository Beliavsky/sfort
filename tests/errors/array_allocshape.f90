program p
    implicit none
    real, allocatable :: v(10)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: array_allocshape.f90:3:26: error: ALLOCATABLE array "v" must have a deferred shape, such as (:)
