! A library calling a subroutine its users pass, with arrays whose bounds
! it passes too (as FSOLVE calls FCN(N, X, FVEC)), and passing it on to
! another procedure that calls it alike: written alone with
! --procedure-interfaces=functions, the dummies get an abstract interface
! assumed from those calls, a2(a1) for X(N), IN for what the library
! cannot change (N, declared INTENT(IN)), else INOUT; the program's
! procedure passed takes its INTENTs.
subroutine solve(fcn, n, x, fvec)
    implicit none
    external fcn
    integer, intent(in) :: n
    double precision :: x(n), fvec(n)
    call step(fcn, n, x, fvec)
    call step(fcn, n, x, fvec)
end subroutine solve

subroutine step(fcn, n, x, fvec)
    implicit none
    external fcn
    integer, intent(in) :: n
    double precision :: x(n), fvec(n)
    double precision :: wa(n)
    call fcn(n, x, wa)
    x = x - 0.5d0*wa
    call fcn(n, x, fvec)
end subroutine step
