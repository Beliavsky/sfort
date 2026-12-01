program p
    implicit none
    type :: point
        real :: x, y = 0
    end type point
    type(point) :: a
    a = point(1.0, 2.0, 3.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: type_constructor_extra.f90:7:25: error: too many arguments to type(point)
