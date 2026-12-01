module m
    implicit none
    type :: t
        integer :: v = 0
    contains
        procedure :: add_int
        generic :: add => add_int
    end type t
contains
    integer function add_int(a, n)
        class(t), intent(in) :: a
        integer, intent(in) :: n
        add_int = a%v + n
    end function add_int
end module m
program p
    use m
    implicit none
    type(t) :: x
    print *, x%add(2.5)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: tbp_generic_nomatch.f90:20:16: error: no binding of generic "add" of type(t) matches these arguments
