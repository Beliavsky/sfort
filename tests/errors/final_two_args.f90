module m
    implicit none
    type :: t
        integer :: v = 0
    contains
        final :: f
    end type t
contains
    subroutine f(x, y)
        type(t), intent(inout) :: x
        integer, intent(in) :: y
        print *, x%v, y
    end subroutine f
end module m
program p
    use m
    implicit none
    type(t) :: a
    a%v = 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: final_two_args.f90:6:18: error: final subroutine "f" must have exactly one argument
