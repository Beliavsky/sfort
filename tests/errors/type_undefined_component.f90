program p
    implicit none
    type :: point
        real :: x, y = 0
    end type point
    type(point) :: a
    print *, a%x
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: type_undefined_component.f90:7:16: error: variable "a%x" is used before it is defined
