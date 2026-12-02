program p
    implicit none
    type :: v
        real, allocatable :: x(:)
    end type v
    type(v) :: a(3)
    print *, a(2)%x(1)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: ragged_unallocated_element.f90:7:19: error: array "a%x" is not allocated
