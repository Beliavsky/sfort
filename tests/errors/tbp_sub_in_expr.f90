module m
    implicit none
    type :: t
        integer :: n = 0
    contains
        procedure :: bump
    end type t
contains
    subroutine bump(self)
        class(t), intent(inout) :: self
        self%n = self%n + 1
    end subroutine bump
end module m
program p
    use m
    implicit none
    type(t) :: x
    print *, x%bump()
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: tbp_sub_in_expr.f90:18:16: error: "bump" is a subroutine; call it with CALL
