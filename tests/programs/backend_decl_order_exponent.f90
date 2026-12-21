! The Fortran backend puts the declarations of a procedure's dummy
! arguments first, each after the named constants it refers to; the letter
! of an exponent or a kind (the d of 1.0d+00, the e of 2.5e3) is not a
! reference to a variable of that name, whose declaration would otherwise
! go before the constant it uses (gfortran: "Symbol 'rk' has no IMPLICIT
! type").
function f(x, q)
    implicit none
    integer, parameter :: rk = kind(1.0d+00)
    integer, parameter :: big = int(2.5e3)
    real(kind=rk) d
    real(kind=rk) e(big/1000)
    real(kind=rk) f
    real(kind=rk) q(3)
    real(kind=rk) x
    d = x + 1.0d+00
    e = d
    q(1) = d
    f = d + e(1)
end function f

program decl_order_exponent
    implicit none
    integer, parameter :: rk = kind(1.0d+00)
    real(kind=rk) f, q(3)
    q = 0
    print *, f(1.0d+00, q), q(1)
end program decl_order_exponent
! EMIT-CONTAINS: integer, parameter :: rk = kind(1.0d+00), big = int(2.5e3)
! EMIT-CONTAINS: real(rk) :: d, e(big/1000)
