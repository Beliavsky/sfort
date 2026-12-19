! The backend writes a REAL literal that starts with its decimal point
! with a 0 before it: .123 as 0.123, -.5d0 as -0.5d0, .25e-3 as 0.25e-3.
program backend_leading_zero
  implicit none
  real, parameter :: c(3) = [.123, -.5, .25e-3]
  double precision :: x
  x = -.5d0 + .125d1
  print *, c, x, 2*.75
end program backend_leading_zero
! EMIT-CONTAINS: [0.123, -0.5, 0.25e-3]
! EMIT-CONTAINS: x = -0.5d0 + 0.125d1
! EMIT-CONTAINS: 2*0.75
! EMIT-LACKS: (.
