program p
    implicit none
    type :: t
        integer, allocatable :: v(:)
    end type t
    type(t), pointer :: q
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: dtptr_alloc_comp.f90:6:25: error: pointers and CLASS variables of type(t) are not supported yet, since it has ALLOCATABLE or POINTER components
