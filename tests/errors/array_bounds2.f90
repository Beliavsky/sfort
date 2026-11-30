program p
    implicit none
    real :: a(3, 4)
    a = 1
    a(2, 5) = 0
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: array_bounds2.f90:5:5: error: index 5 is outside the bounds 1:4 of dimension 2 of array "a"
