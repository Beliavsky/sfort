program p
    implicit none
    type :: t
        integer :: i
    end type t
    type(t), parameter :: zero = t(0)
    call reset(zero)
contains
    subroutine reset(x)
        type(t), intent(out) :: x
        x%i = 0
    end subroutine reset
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: dt_parameter_intent_out.f90:7:16: error: cannot pass PARAMETER "zero" to argument "x", which is INTENT(OUT)
