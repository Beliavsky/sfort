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
    print *, h%v
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: dtptr_null_deref.f90:15:16: error: a pointer to a derived type is null (not associated)
