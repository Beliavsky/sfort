program p
    implicit none
    type :: point
        real :: x, y = 0
    end type point
    type(point) :: a
    a%z = 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: type_unknown_component.f90:7:7: error: type(point) has no component "z"
