program p
    implicit none
    integer :: n, s(8)
    call random_seed(size=n, get=s)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: random_seed_two_args.f90:4:5: error: RANDOM_SEED takes at most one argument
