program p
    implicit none
    type :: t
        integer :: i
    end type t
    type :: u
        integer :: i
    end type u
    type(t) :: v = u(1)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: dt_initial_wrong_type.f90:9:20: error: the initial value of "v" must be a structure constructor, such as t(...)
