program p
    implicit none
    type :: t
        integer :: v = 0
    end type t
    type(t) :: x(3)
    type(t), pointer :: a(:)
    a => x
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: dtptr_array_no_target.f90:8:10: error: "x" needs the TARGET attribute to be the target of a pointer
