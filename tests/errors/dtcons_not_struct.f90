program p
    implicit none
    type :: t
        integer :: a
    end type t
    type(t) :: x(2)
    x = [t(1), 2]
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: dtcons_not_struct.f90:7:16: error: every item of this array constructor must be of type(t)
