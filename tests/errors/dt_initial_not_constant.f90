program p
    implicit none
    type :: t
        integer :: i
    end type t
    integer :: n = 3
    type(t) :: v = t(n)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: dt_initial_not_constant.f90:7:22: error: "n" is a variable, not a named constant
