! BESSEL_JN(N1, N2, X) and BESSEL_YN(N1, N2, X): arrays of orders, both kinds,
! from variables (gfortran's library) and empty ranges.
program bessel_three_args
implicit none
real :: x = 1.5, v(4)
double precision :: d = 2.0d0
integer :: n1 = 1, n2 = 4
print *, bessel_jn(0, 3, x)
print *, bessel_yn(1, 2, d)
v = bessel_jn(n1, n2, 0.5)
print *, v, size(bessel_yn(2, 1, x))
print *, sum(bessel_jn(0, 5, 10.0d0)), bessel_jn(2, x), bessel_jn(0, 2, 0.0)
end program bessel_three_args
