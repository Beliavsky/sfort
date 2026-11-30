program p
    implicit none
    integer :: m(2, 2)
    m(1, 1) = 1
    m(2, 1) = 2
    print *, sum(m)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: array_undef.f90:6:18: error: array element "m(1,2)" is used before it is defined
