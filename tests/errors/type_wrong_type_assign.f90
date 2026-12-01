program p
    implicit none
    type :: point
        real :: x, y = 0
    end type point
    type(point) :: a
    a = 1.0
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: type_wrong_type_assign.f90:7:9: error: cannot assign a value that is not of derived type to a type(point) variable
