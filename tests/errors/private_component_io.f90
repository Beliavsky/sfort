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
    print *, x
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: private_component_io.f90:12:5: error: an input or output item of type(t) cannot be used here: its component "secret" is PRIVATE to its module
