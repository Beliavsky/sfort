program p
    implicit none
    type :: t
        integer :: i
    end type t
    type(t), parameter :: zero = t(0)
    zero%i = 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: dt_parameter_component_assign.f90:7:10: error: cannot assign to PARAMETER "zero"
