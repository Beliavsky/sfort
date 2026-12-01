module m
    implicit none
    type :: t
        integer :: v = 0
    contains
        procedure :: f
        generic, nopass :: g => f
    end type t
contains
    integer function f(a)
        class(t), intent(in) :: a
        f = a%v
    end function f
end module m
program p
    use m
    implicit none
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: tbp_generic_attr.f90:7:25: error: the NOPASS attribute is not allowed for GENERIC
