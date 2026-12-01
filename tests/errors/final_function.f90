module m
    implicit none
    type :: t
        integer :: v = 0
    contains
        final :: f
    end type t
contains
    integer function f(x)
        type(t), intent(in) :: x
        f = x%v
    end function f
end module m
program p
    use m
    implicit none
    type(t) :: a
    a%v = 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: final_function.f90:6:18: error: final subroutine "f" must be a subroutine
