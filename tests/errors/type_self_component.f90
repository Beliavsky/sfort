program p
    implicit none
    type :: t
        type(t) :: next
    end type t
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: type_self_component.f90:4:9: error: a type cannot contain a component of its own type (that needs pointers)
