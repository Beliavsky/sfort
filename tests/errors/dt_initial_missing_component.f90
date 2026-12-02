program p
    implicit none
    type :: t
        integer :: i
        real :: x
    end type t
    type(t) :: v = t(1)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: dt_initial_missing_component.f90:7:20: error: component "x" of type(t) has no default value, so the constructor must give it
