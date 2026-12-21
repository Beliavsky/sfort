! A file defining its own ERF, and a procedure that says INTRINSIC ERF to
! call the intrinsic: in the backend's module of procedures the INTRINSIC
! statement is written once, not repeated by the one the backend adds for
! names of the module's procedures (as in the NSWC library's DERFI).
real function erf(x)
    implicit none
    real, intent(in) :: x
    erf = 2.0 * x
end function erf

double precision function derfi(p)
    implicit none
    double precision, intent(in) :: p
    intrinsic erf
    derfi = erf(p)
end function derfi

double precision function both(p)
    implicit none
    double precision, intent(in) :: p
    intrinsic erf, erfc
    both = erf(p) + erfc(p)
end function both

program main
    implicit none
    real, external :: erf
    double precision :: derfi, both
    print '(f8.5)', erf(0.25)
    print '(f8.5)', derfi(0.5d0)
    print '(f8.5)', both(0.5d0)
end program main
! EMIT-CONTAINS: intrinsic :: erf, erfc
! EMIT-LACKS: intrinsic :: erf, erfc, erf
