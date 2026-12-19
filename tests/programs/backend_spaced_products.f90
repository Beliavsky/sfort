! A product at the top of a statement's expression with a factor in
! parentheses or a function reference is written with blanks around its *
! and /; one of names and numbers, one inside a sum, an argument or a
! subscript, and a relation's operand stay tight.
program backend_spaced_products
  implicit none
  real :: r, b = 2.0, z = 1.5, a = 0.5, lnx = 0.3, bm1 = 1.0, x(3) = 1.0, c = 0.25, d = 4.0
  integer :: n = 2, m = 3, k
  !$ print *, 'omp'
  ! a comment
  r = b*(1.0 + g(b))*exp(b*log(z))   ! trailing
  r = r*exp(a*lnx)*exp(0.5*bm1*lnx)
  c = a*b + c*d
  k = 2*n*m
  d = x(n)*x(m)/b
  d = -a*sqrt(b)
  d = r/(a + b)
  if (a*g(b) > 1.0) d = b*sqrt(a) ! why
  print *, r, c, k, d, g(a*sqrt(b))
contains
  real function g(t)
    real, intent(in) :: t
    g = 2*t
  end function g
end program backend_spaced_products
! EMIT-CONTAINS: r = b * (1.0 + g(b)) * exp(b*log(z))
! EMIT-CONTAINS: r = r * exp(a*lnx) * exp(0.5*bm1*lnx)
! EMIT-CONTAINS: c = a*b + c*d
! EMIT-CONTAINS: k = 2*n*m
! EMIT-CONTAINS: d = x(n)*x(m)/b
! EMIT-CONTAINS: d = -a * sqrt(b)
! EMIT-CONTAINS: d = r / (a + b)
! EMIT-CONTAINS: if (a*g(b) > 1.0) d = b * sqrt(a)
! EMIT-CONTAINS: g(a*sqrt(b))
! EMIT-CONTAINS: ! a comment
! EMIT-CONTAINS: ! trailing
