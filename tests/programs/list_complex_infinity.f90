! List-directed output writes an infinite part of a COMPLEX value as "Inf"
! (with its sign; "+Inf" with SIGN='PLUS'), as gfortran does, though a REAL
! infinity is "Infinity".
program list_complex_infinity
    use, intrinsic :: ieee_arithmetic
    implicit none
    real :: x
    real(8) :: y
    x = ieee_value(x, ieee_positive_inf)
    y = ieee_value(y, ieee_negative_inf)
    print *, x, cmplx(x, -x), cmplx(y, 1.0d0, 8)
    print *, cmplx(1.5, x), cmplx(ieee_value(x, ieee_quiet_nan), x)
    write (*, *, sign='plus') x, cmplx(x, -x), cmplx(-y, 2.0d0, 8)
    write (*, *, decimal='comma') cmplx(x, 2.5)
end program list_complex_infinity
