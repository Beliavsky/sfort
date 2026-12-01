program p
    implicit none
    integer, allocatable :: a(:)
    real, allocatable :: b(:)
    call move_alloc(a, b)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: move_alloc_mismatch.f90:5:5: error: the arguments of MOVE_ALLOC must have the same type, kind and rank
