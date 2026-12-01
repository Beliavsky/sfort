program p
    implicit none
    type :: t
        real, allocatable :: x(3)
    end type t
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: alloc_comp_explicit_shape.f90:4:31: error: ALLOCATABLE component "x" must have a deferred shape, such as (:)
