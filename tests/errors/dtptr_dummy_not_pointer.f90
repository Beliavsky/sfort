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
module m2
    use m
contains
    subroutine s(p)
        type(node), pointer, intent(inout) :: p
    end subroutine s
end module m2
program p
    use m2
    implicit none
    type(node) :: x
    call s(x)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: dtptr_dummy_not_pointer.f90:22:12: error: argument "p" of "s" is a pointer to type(node), so it must be such a pointer
