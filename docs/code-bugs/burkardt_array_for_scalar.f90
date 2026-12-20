! John Burkardt's disk_rule_test.f90:141: call disk01_monomial_integral ( e,
! exact ), with real exact(15), the table of exact values, for the scalar
! dummy integral, so exact(1) is overwritten. (navier_stokes_3d_exact_test,
! gegenbauer_polynomial_test and sgmga.f90:740 pass arrays for scalars too.)
! An array actual needs an array dummy, unless it is an element (F2018
! 15.5.2.4).
program burkardt_array_for_scalar
  implicit none
  real :: exact(3) = [1.0, 2.0, 3.0]
  call integral_of ( 2, exact )
  print *, exact
end program burkardt_array_for_scalar
subroutine integral_of ( e, integral )
  implicit none
  integer e
  real integral
  integral = 10.0 * e
end subroutine integral_of
