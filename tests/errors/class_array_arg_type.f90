module m
    implicit none
    type :: t
        integer :: v = 0
    end type t
    type :: u
        integer :: v = 0
    end type u
contains
    subroutine s(x)
        class(t), intent(in) :: x(:)
        print *, size(x)
    end subroutine s
end module m
program p
    use m
    implicit none
    type(u) :: a(3)
    call s(a)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: class_array_arg_type.f90:19:12: error: argument "x" of "s" must be of type(t) or an extension of it, not type(u)
