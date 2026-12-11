program p
    implicit none
    type :: t
        integer, allocatable :: v(:)
    end type
    type(t) :: a = t([1, 2])
    print *, a%v
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ctor_alloc_component_init.f90:6:22: error: the initial value of ALLOCATABLE or POINTER component "v" must be NULL()
