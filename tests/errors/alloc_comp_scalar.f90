program p
    implicit none
    type :: t
        real, allocatable :: x
    end type t
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: alloc_comp_scalar.f90:4:30: error: ALLOCATABLE scalar components are not supported yet; "x" needs a shape such as (:)
