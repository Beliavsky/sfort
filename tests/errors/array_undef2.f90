program p
    implicit none
    integer :: m(3)
    m(1) = 1
    print *, m(2) + 1
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: array_undef2.f90:5:14: error: array element "m(2)" is used before it is defined
