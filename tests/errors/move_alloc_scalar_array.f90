program p
integer, allocatable :: k, v(:)
call move_alloc(k, v)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: move_alloc_scalar_array.f90:3:1: error: the arguments of MOVE_ALLOC must have the same type, kind and rank
