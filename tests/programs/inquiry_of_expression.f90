! KIND and the other numeric inquiries of an operation on variables, in a
! constant expression (a KIND= argument, a named constant): only the type
! is used, as gfortran and ifx accept. (gfortran's COMPLEX(X, Y) is written
! CMPLX(X, Y, KIND(X + Y)).)
program inquiry_of_expression
  implicit none
  real :: a = 1, b = 2
  double precision :: d = 3
  integer, parameter :: k = kind(a * 2.0d0)
  print *, cmplx(a, b, kind(a + b)), cmplx(a, d, kind(a + d))
  print *, k, digits(a + d), huge(-a)
end program inquiry_of_expression
