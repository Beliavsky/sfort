program p
    implicit none
    integer :: s(2) = [1, 2]
    call random_seed(put=s)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: random_seed_put_short.f90:4:26: error: the PUT argument of RANDOM_SEED has 2 elements; it needs at least 8
