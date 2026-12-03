program p
    implicit none
    type :: t
        integer, allocatable :: v(:)
    end type t
    type(t), pointer :: a(:)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: dtptr_array.f90:6:25: error: arrays of pointers to type(t) are not supported yet, since it has ALLOCATABLE or POINTER components
