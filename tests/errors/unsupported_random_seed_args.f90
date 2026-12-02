program p
integer :: k
integer, allocatable :: s(:)
call random_seed(size=k)
allocate (s(k)); s = 1
call random_seed(put=s)
call random_seed(get=s)
print *, k > 0
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_random_seed_args.f90:4:1: error: RANDOM_SEED arguments are not supported yet (they are arrays)
