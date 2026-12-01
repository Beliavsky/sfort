program p
    implicit none
    type :: point
        real :: x, y = 0
    end type point
    type(point) :: a
    a = point(y=2.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: type_missing_component.f90:7:9: error: component "x" of type(point) has no default value, so the constructor must give it
