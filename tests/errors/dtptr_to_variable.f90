module m
    implicit none
    type :: node
        integer :: v = 0
        type(node), pointer :: next => null()
    end type node
    type :: other
        integer :: w
    end type other
end module m
program p
    use m
    implicit none
    type(node), target :: x
    type(node), pointer :: h
    h => x
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: dtptr_to_variable.f90:16:10: error: pointing to a type(node) variable is not supported yet; only to objects allocated through pointers
