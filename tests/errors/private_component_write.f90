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
    x%secret = 3
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: private_component_write.f90:12:7: error: component "secret" of type(t) is PRIVATE to its module
