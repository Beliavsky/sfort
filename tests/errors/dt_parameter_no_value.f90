program p
    implicit none
    type :: t
        integer :: i
    end type t
    type(t), parameter :: zero
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: dt_parameter_no_value.f90:6:31: error: PARAMETER "zero" requires an initializer
