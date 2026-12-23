! Accuracy, not conformance: on Linux, gfortran takes REAL(4) GAMMA from
! glibc's tgammaf, which is off by up to two ulps: gamma(2.5) is 1.32934058,
! not 1.32934034 (the correctly rounded value of 1.3293403881...), and
! gamma(4.0) is not exactly 6. gfortran on Windows (MinGW-w64) and sfort
! give the correctly rounded values. Tests intrinsics_math2008 and
! backend_f77_dummies keep their output in .out files for it.
program glibc_gamma_real4
    implicit none
    real :: x = 2.5, y = 4.0
    print *, gamma(x), gamma(y)/6.0
end program glibc_gamma_real4
