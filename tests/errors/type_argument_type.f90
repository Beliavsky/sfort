module m
    implicit none
    type :: a_t
        real :: x
    end type a_t
    type :: b_t
        real :: x
    end type b_t
contains
    subroutine s(v)
        type(a_t), intent(in) :: v
        print *, v%x
    end subroutine s
end module m
program p
    use m
    type(b_t) :: b
    b = b_t(1.0)
    call s(b)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: type_argument_type.f90:19:12: error: argument "v" of "s" must be type(a_t), not type(b_t)
