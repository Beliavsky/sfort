! John Burkardt's chebyshev_polynomial_test.f90:326: call t_polynomial ( 1,
! n, x, fx2 ), with scalars x and fx2 for the dummies x(m) and v(m,0:n), the
! FORTRAN 77 habit of passing a scalar for an array of 1 element (and 23
! other programs: see code-bugs.md). A scalar actual for an array dummy
! must be an array element or CHARACTER (F2018 15.5.2.4).
program burkardt_scalar_for_array
  implicit none
  real :: x = 0.5, fx
  call square ( 1, x, fx )
  print *, fx
end program burkardt_scalar_for_array
subroutine square ( m, x, v )
  implicit none
  integer m
  real x(m), v(m)
  v = x * x
end subroutine square
