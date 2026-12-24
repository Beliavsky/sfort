! REAL(4) GAMMA, correctly rounded. The output is in the .out file: gfortran
! on Linux takes REAL(4) GAMMA from glibc's tgammaf, up to two ulps off
! (gamma(2.5) 1.32934058, not 1.32934034; gamma(4.0) 6.00000048, not 6).
program gamma_real4
    implicit none
    real :: x, y
    x = 2.5
    y = 4.0
    print *, gamma(x), gamma(y)
    print *, gamma(y) == 6.0
end program gamma_real4
