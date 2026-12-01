program p
    implicit none
    type :: t
        integer :: a
    end type t
    type :: u
        integer :: a
    end type u
    type(t) :: x(2)
    x = [t(1), u(2)]
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: dtcons_wrong_type.f90:10:16: error: every item of this array constructor must be of type(t), not type(u)
