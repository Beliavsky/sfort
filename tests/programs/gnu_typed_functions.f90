! gfortran's functions with a standard equivalent, given a type as old
! programs give them (INTEGER IARGC, DOUBLE PRECISION LGAMMA): still those
! functions, as in gfortran. LGAMMA is LOG_GAMMA, BESJ0 BESSEL_J0, BESJN
! BESSEL_JN, IMAG and IMAGPART AIMAG, REALPART REAL, DGAMMA GAMMA,
! COMPLEX(X, Y) CMPLX of the more precise kind; the backend writes the standard names and drops the
! declarations, which no longer name anything.
program gnu_typed_functions
  implicit none
  double precision lgamma, dgamma, x
  real etime, tarray(2)
  double complex zz
  real besj0
  integer iargc
  complex(8) :: z = (1.5d0, -2.5d0)
  x = 4.5d0
  print '(f14.10)', lgamma(x), exp(lgamma(5.0d0))
  print '(f12.8)', besj0(1.0), besjn(2, 1.5d0), besy1(2.0d0)
  print *, iargc()
  print '(3f8.3)', imag(z), imagpart(z), realpart(z)
  zz = complex(1.5d0, 2.5)
  print *, zz, kind(complex(1, 2)), kind(complex(1, 2.0d0))
  print '(f12.6)', dgamma(x)
  print *, etime(tarray) >= 0
end program gnu_typed_functions
! EMIT-CONTAINS: print '(f14.10)', log_gamma(x), exp(log_gamma(5.0_dp))
! EMIT-CONTAINS: bessel_j0(1.0), bessel_jn(2, 1.5_dp), bessel_y1(2.0_dp)
! EMIT-CONTAINS: print *, command_argument_count()
! EMIT-CONTAINS: print '(3f8.3)', aimag(z), aimag(z), real(z)
! EMIT-CONTAINS: zz = cmplx(1.5_dp, 2.5, kind=kind(1.5_dp + 2.5))
! EMIT-CONTAINS: print '(f12.6)', gamma(x)
! EMIT-LACKS: iargc
! EMIT-LACKS: :: lgamma
