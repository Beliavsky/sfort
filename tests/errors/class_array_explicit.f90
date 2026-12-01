module m
    implicit none
    type :: t
        integer :: v = 0
    end type t
contains
    subroutine s(x)
        class(t), intent(in) :: x(3)
        print *, x(1)%v
    end subroutine s
end module m
program p
    use m
    implicit none
    type(t) :: a(3)
    call s(a)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: class_array_explicit.f90:8:33: error: CLASS dummy arrays with an explicit shape are not supported yet; give "x" an assumed shape, such as (:)
