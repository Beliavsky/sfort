! gfortran 17 (quality, not conformance): at run time, TANPI(0.25d0) is
! 0.99999999999999989, though tan(pi/4) is exactly 1, and ASINPI(0.5d0) is
! 0.16666666666666669 rather than the correctly rounded 0.16666666666666666.
! The same calls with constant arguments, folded at compile time, are exact.
program gfortran_tanpi_runtime
implicit none
double precision :: q = 0.25d0, h = 0.5d0
print *, tanpi(q), asinpi(h)
print *, tanpi(0.25d0), asinpi(0.5d0)
end program gfortran_tanpi_runtime
