module m
    implicit none
    type :: t
        integer :: v = 0
    contains
        final :: f
    end type t
    type :: u
        integer :: w = 0
    end type u
contains
    subroutine f(x)
        type(u), intent(inout) :: x
        print *, x%w
    end subroutine f
end module m
program p
    use m
    implicit none
    type(t) :: a
    a%v = 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: final_wrong_type.f90:6:18: error: the argument of final subroutine "f" must be of type(t)
