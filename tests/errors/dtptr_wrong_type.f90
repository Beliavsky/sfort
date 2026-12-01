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
    type(node), pointer :: h => null()
    type(other), pointer :: o => null()
    h => o
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: dtptr_wrong_type.f90:16:10: error: a pointer to type(node) cannot point to a type(other)
