! The specific names of FORTRAN 77 intrinsics.
program intrinsics_specific
    implicit none
    integer :: i, j
    real :: x, y
    real(8) :: u, w
    complex :: z
    i = -7
    j = 3
    x = 2.75
    y = -1.5
    u = 2.25d0
    w = 0.5d0
    z = (3.0, 4.0)
    print *, iabs(i), isign(j, i), idim(j, i), max0(i, j, 5), min0(i, j), amax0(i, j), amin0(i, j)
    print *, amod(x, y), amax1(x, y), amin1(x, y), max1(x, y), min1(x, y), ifix(x), alog(x), alog10(x)
    print *, dabs(-u), dsqrt(u), dexp(w), dlog(u), dlog10(u), dsin(w), dcos(w), dtan(w)
    print *, dasin(w), dacos(w), datan(w), datan2(w, u), dsinh(w), dcosh(w), dtanh(w)
    print *, dmod(u, w), dsign(u, -w), ddim(u, w), dmax1(u, w, 1d0), dmin1(u, w), idint(u), idnint(u)
    print *, dnint(u), dint(u), cabs(z), csqrt(z), cexp(z), clog(z), csin(z), ccos(z)
    print *, iabs([1, -2, 3]), dsqrt([4d0, 9d0])
end program intrinsics_specific
