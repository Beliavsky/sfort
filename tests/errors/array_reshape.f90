program p
    implicit none
    integer :: m(2, 3)
    m = reshape([1, 2, 3, 4], [2, 3])
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: array_reshape.f90:4:9: error: RESHAPE needs 6 elements but its SOURCE has 4
