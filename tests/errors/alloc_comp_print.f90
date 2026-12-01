program p
    implicit none
    type :: t
        integer, allocatable :: x(:)
    end type t
    type(t) :: a
    a%x = [1, 2]
    print *, a
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: alloc_comp_print.f90:8:14: error: a structure with ALLOCATABLE components cannot be an input or output item; use its components
