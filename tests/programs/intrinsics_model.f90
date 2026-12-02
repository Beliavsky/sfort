! The floating-point model intrinsics, DIM, DPROD, and REAL inquiries.
program intrinsics_model
    implicit none
    real :: x, y, v(3)
    real(8) :: u, w
    integer :: k
    x = 10.0
    y = -3.5
    u = 0.1d0
    w = 1234.5678d0
    k = 3
    print *, fraction(x), exponent(x), scale(x, k), set_exponent(x, 1), spacing(x), rrspacing(x)
    print *, fraction(u), exponent(u), scale(u, -k), set_exponent(w, 0), spacing(w), rrspacing(u)
    print *, nearest(x, 1.0), nearest(x, -1.0), nearest(u, 2d0), exponent(0.0), fraction(-0.75)
    print *, dim(x, y), dim(y, x), dim(u, w), dprod(x, y), dprod(1.1, 1.1)
    print *, maxexponent(x), minexponent(x), maxexponent(u), minexponent(u)
    v = [0.5, 3.0, 100.0]
    print *, exponent(v), fraction(v), scale(v, 2), spacing(v)
end program intrinsics_model
