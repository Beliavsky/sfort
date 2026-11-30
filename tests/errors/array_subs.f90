program p
    implicit none
    integer :: m(2, 2)
    m(1) = 0
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: array_subs.f90:4:5: error: array "m" has rank 2, but 1 subscript is given
