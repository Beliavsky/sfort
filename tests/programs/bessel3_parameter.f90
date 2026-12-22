! BESSEL_JN(N1, N2, X) and BESSEL_YN as the values of named constant
! arrays, implied-shape too, folded as gfortran folds them.
program bessel3_parameter
    implicit none
    real, parameter :: a(*) = bessel_jn(0, 2, 1.0)
    real, parameter :: b(3) = bessel_yn(1, 3, 2.0)
    real :: c(2)
    c = bessel_jn(0, 1, 1.0)
    print *, a
    print *, b
    print *, c, size(a)
end program bessel3_parameter
