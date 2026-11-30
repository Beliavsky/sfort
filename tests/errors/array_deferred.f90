program p
    implicit none
    real :: v(:)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: array_deferred.f90:3:13: error: array "v" with a deferred shape (:) must be ALLOCATABLE
