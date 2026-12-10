! A generic's specifics differ in their number of arguments: unary and
! binary minus in one OPERATOR interface, and a specific with an OPTIONAL
! argument beside one without. (The backend keeps the specifics used.)
module arity_mod
    implicit none
    type :: vec
        real :: x
    end type vec
    interface operator(-)
        module procedure sub_vec, neg_vec
    end interface
    interface scaled
        module procedure scaled_two, scaled_opt
    end interface
contains
    type(vec) function sub_vec(a, b)
        type(vec), intent(in) :: a, b
        sub_vec = vec(a%x - b%x)
    end function sub_vec
    type(vec) function neg_vec(a)
        type(vec), intent(in) :: a
        neg_vec = vec(-a%x)
    end function neg_vec
    real function scaled_two(a, b)
        real, intent(in) :: a, b
        scaled_two = a*b
    end function scaled_two
    integer function scaled_opt(i, k)
        integer, intent(in) :: i
        integer, intent(in), optional :: k
        scaled_opt = 10*i
        if (present(k)) scaled_opt = k*i
    end function scaled_opt
end module arity_mod

program generic_specific_arity
    use arity_mod
    implicit none
    type(vec) :: a, c
    a = vec(1.5)
    c = -a
    print *, c%x
    print *, scaled(3), scaled(3, 4), scaled(2.0, 2.5)
end program generic_specific_arity
