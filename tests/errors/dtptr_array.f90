program p
    implicit none
    type :: t
        integer :: v
    end type t
    type(t), pointer :: a(:)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: dtptr_array.f90:6:25: error: arrays of pointers to derived types are not supported yet
