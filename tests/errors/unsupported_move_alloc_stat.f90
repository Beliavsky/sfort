program p
integer, allocatable :: a(:), b(:)
integer :: st
a = [1, 2]
call move_alloc(a, b, stat=st)
print *, b, st, allocated(a)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_move_alloc_stat.f90:5:23: error: MOVE_ALLOC has no argument named STAT
