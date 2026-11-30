program p
    implicit none
    integer :: x(3), m(2, 2)
    x = m
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: array_rank.f90:4:9: error: cannot assign an array of rank 2 to "x", which has rank 1
