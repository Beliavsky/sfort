! gfortran 16.2: a structure constructor given the result of a function
! whose result is CHARACTER(:), ALLOCATABLE, called with an assumed-length
! dummy argument, crashes the compiler ("internal compiler error: in
! expand_expr_real_1, at expr.cc:11648"). Expected: a/
! gfortran 17 compiles it. Assigning the function result to a variable
! first, and giving the constructor that variable, works around it.
module m
implicit none
type :: string_t
    character(:), allocatable :: s
end type string_t
contains
function f(d) result(r)
    character(*), intent(in) :: d
    character(:), allocatable :: r
    r = d//'/'
end function f
subroutine show(d)
    character(*), intent(in) :: d
    type(string_t) :: x
    x = string_t(f(d))
    print '(a)', x%s
end subroutine show
end module m

program gfortran16_constructor_deferred_result
use m
implicit none
call show('a')
end program gfortran16_constructor_deferred_result
