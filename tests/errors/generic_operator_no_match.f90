module m
    implicit none
    type :: t
        integer :: a
    end type t
    interface operator(+)
        module procedure add
    end interface
contains
    type(t) function add(x, y)
        type(t), intent(in) :: x, y
        add = t(x%a + y%a)
    end function add
end module m
program p
    use m
    implicit none
    type(t) :: x
    x = t(1)
    print *, x + 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: generic_operator_no_match.f90:20:16: error: no specific function of operator(+) matches these operands
