module m
    implicit none
    type :: t
        integer :: open = 1
        integer, private :: secret = 2
    end type t
end module m
program p
    use m
    implicit none
    type(t) :: x
    x = t(1, 5)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: private_component_constructor.f90:12:14: error: a structure constructor of type(t) outside its module cannot give its PRIVATE component "secret"
