program p
    implicit none
    type :: t
        integer, allocatable :: x(:) = 1
    end type t
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: alloc_comp_default.f90:4:34: error: an ALLOCATABLE component cannot have a default value
