program p
    implicit none
    type :: t
        integer, allocatable :: x(:)
    end type t
    type(t) :: a
    print *, size(a%x)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: alloc_comp_unallocated_use.f90:7:21: error: array "a%x" is not allocated
