program p
    implicit none
    real :: a(2)
    dimension a(3)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: attr_shape_twice.f90:4:15: error: the shape of "a" is given twice
