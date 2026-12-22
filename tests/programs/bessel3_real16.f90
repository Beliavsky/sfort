! The three-argument BESSEL_JN and BESSEL_YN of a REAL(16) X: the host's
! real(16) functions at run time; with constant arguments and X = 0, the
! values gfortran folds (J0(0) = 1, Jn(0) = 0, at run time Yn(0) = -Infinity).
program bessel3_real16
    implicit none
    integer :: n1 = 1, n2 = 3
    real(16) :: x = 1.5_16, z = 0
    print '(3es42.33)', bessel_jn(n1, n2, x)
    print '(3es42.33)', bessel_yn(n1, n2, x)
    print '(2es42.33)', bessel_jn(0, 1, z)
    print *, bessel_yn(n1, n2, z)
    print '(2f6.1)', bessel_jn(0, 1, 0.0_16), bessel_jn(1, 2, 0.0_16)
end program bessel3_real16
