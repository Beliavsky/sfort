program p
    implicit none
    type :: t
        integer, private :: secret = 2
    end type t
    type(t) :: x
    print *, x
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: private_component_in_program.f90:4:9: error: a PRIVATE component is only meaningful in a type defined in a module
