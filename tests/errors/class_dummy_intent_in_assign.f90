module m
    implicit none
    type :: t
        integer :: n = 0
    end type t
contains
    subroutine set(x)
        class(t), intent(in) :: x
        x%n = 1
    end subroutine set
end module m
program p
    use m
    implicit none
    type(t) :: y
    call set(y)
    print *, y%n
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: class_dummy_intent_in_assign.f90:9:9: error: cannot assign to INTENT(IN) argument "x"
