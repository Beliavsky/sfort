module m
    implicit none
    type :: t
        integer :: open = 1
        integer, private :: secret
    end type t
end module m
program p
    use m
    implicit none
    type(t) :: x
    x = t(4)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: private_component_no_default.f90:12:9: error: the structure constructor of type(t) cannot be used here: its PRIVATE component "secret" has no default value
