program p
    type :: t
        integer, allocatable :: v(:)
    end type t
    type(t) :: x
    print *, storage_size(x)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: storage_size_alloc_comp.f90:6:14: error: STORAGE_SIZE of type(t) is not supported yet, since it has ALLOCATABLE or POINTER components
