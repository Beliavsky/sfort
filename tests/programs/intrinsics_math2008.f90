! The Fortran 2008 elemental functions: inverse hyperbolic, error and gamma
! functions, Bessel functions and HYPOT. (sfort takes them from the system's
! math library, as gfortran's programs do, so the last digits are the
! system's; REAL(4) GAMMA, which sfort computes correctly rounded, is in
! gamma_real4.)
program intrinsics_math2008
    implicit none
    real :: x, y
    real(8) :: u, w, v(3)
    integer :: n
    x = 0.5
    y = 2.5
    u = 0.5d0
    w = 2.5d0
    n = 2
    print *, asinh(x), acosh(y), atanh(x)
    print *, asinh(u), acosh(w), atanh(u)
    print *, erf(x), erfc(x), erfc_scaled(y), log_gamma(y)
    print *, erf(u), erfc(u), erfc_scaled(w), gamma(w), log_gamma(w)
    print *, bessel_j0(y), bessel_j1(y), bessel_y0(y), bessel_y1(y), bessel_jn(n, y), bessel_yn(n, y)
    print *, bessel_j0(w), bessel_j1(w), bessel_y0(w), bessel_y1(w), bessel_jn(n, w), bessel_yn(n, w)
    print *, hypot(x, y), hypot(u, w)
    v = [0.25d0, 1.5d0, 4.0d0]
    print *, erf(v), gamma(v), asinh(v)
end program intrinsics_math2008
