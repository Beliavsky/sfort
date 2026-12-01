module m
    implicit none
    type :: t
        integer :: v = 0
    contains
        final :: f
    end type t
contains
    subroutine f(x)
        class(t), intent(inout) :: x
        print *, x%v
    end subroutine f
end module m
program p
    use m
    implicit none
    type(t) :: a
    a%v = 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: final_class_arg.f90:6:18: error: the argument of final subroutine "f" cannot be polymorphic
