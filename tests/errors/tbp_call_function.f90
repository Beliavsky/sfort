module m
    implicit none
    type :: t
        integer :: n = 0
    contains
        procedure :: get
    end type t
contains
    integer function get(self)
        class(t), intent(in) :: self
        get = self%n
    end function get
end module m
program p
    use m
    implicit none
    type(t) :: x
    call x%get()
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: tbp_call_function.f90:18:12: error: "get" is a function binding; use it in an expression, not with CALL
