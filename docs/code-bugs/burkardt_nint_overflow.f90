! John Burkardt's r8lib.f90:2610, in R8_CHOOSE: value = real ( nint ( exp (
! facn - fack - facnmk ) ), kind = rk8 ), an INTEGER(4) NINT of a binomial
! coefficient that does not fit (barycentric_interp_1d_test). The result
! of NINT must be representable in its kind (F2018 16.9.141).
program burkardt_nint_overflow
  implicit none
  real ( kind = 8 ) :: x = 1.0d12
  print *, real ( nint ( x ), kind = 8 )
end program burkardt_nint_overflow
