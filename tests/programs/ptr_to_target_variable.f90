! A pointer to a derived type pointing to a TARGET variable of the main
! program (held as an object of the type's heap, so pointers can alias it).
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
program ptr_to_target_variable
    use m
    implicit none
    type(node), target :: x
    type(node), pointer :: h
    h => x
    h%v = 7
    print *, x%v, associated(h, x), associated(h%next)
end program ptr_to_target_variable
