! A component of a parenthesized expression, (a + b)%x as Python allows, is not Fortran.
module m
    implicit none
    type :: v
        real :: x, y
    end type v
    interface operator(+)
        module procedure add
    end interface
contains
    pure function add(a, b) result(c)
        type(v), intent(in) :: a, b
        type(v) :: c
        c = v(a%x + b%x, a%y + b%y)
    end function add
    type(v) function f()
        f = v(5.0, 6.0)
    end function f
end module m

program p
    use m
    implicit none
    type(v) :: a, b
    character(4) :: s
    a = v(1.0, 2.0)
    b = v(3.0, 4.0)
    s = 'abcd'
    print *, (a + b)%x
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: component_of_expression.f90:29:21: error: a component of an expression, as in (a + b)%x, is not Fortran; name the value first: associate (t => ...) ... t%x ... end associate
