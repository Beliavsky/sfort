! gfortran's specific names for COMPLEX(8): CDABS and ZABS, CDSQRT and ZSQRT,
! CDEXP and ZEXP, CDLOG and ZLOG, CDSIN and ZSIN, CDCOS and ZCOS (errors with
! -std=), elemental (Fujitsu 0068).
program gnu_complex8_specifics
  implicit none
  complex(8) :: z = (3.0d0, 4.0d0), w(2) = [(1.0d0, 0.0d0), (0.0d0, 2.0d0)]
  print '(f8.4)', cdabs(z), zabs(z)
  print '(2f9.5)', cdsqrt(z), zsqrt(z), cdexp(z/4), zexp(z/4)
  print '(2f9.5)', cdlog(z), zlog(z), cdsin(z/4), zsin(z/4), cdcos(z/4), zcos(z/4)
  print '(2f8.4)', cdabs(w)
  print *, kind(cdabs(z)), kind(cdsqrt(z))
end program gnu_complex8_specifics
