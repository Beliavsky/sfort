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
    print *, x%secret
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: private_component_read.f90:12:16: error: component "secret" of type(t) is PRIVATE to its module
