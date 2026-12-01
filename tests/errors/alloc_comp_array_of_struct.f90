program p
    implicit none
    type :: t
        real, allocatable :: x(:)
    end type t
    type(t) :: a(3)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: alloc_comp_array_of_struct.f90:6:17: error: arrays of a derived type with ALLOCATABLE array components are not supported yet
