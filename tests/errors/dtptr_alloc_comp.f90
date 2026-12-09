program p
    implicit none
    type :: t
        integer, allocatable :: v(:)
    end type t
    type(t), pointer :: q
    allocate (q)
end program p
! A pointer to a type with ALLOCATABLE components can point to elements of an
! array of the type, but not be allocated.
! EXPECT-EXIT: 1
! EXPECT-STDERR: dtptr_alloc_comp.f90:7:15: error: pointers to type(t) are not supported yet, since it has ALLOCATABLE or POINTER components
