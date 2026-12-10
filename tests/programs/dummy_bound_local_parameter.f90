! Explicit-shape dummy arrays whose bounds use the procedure's own
! PARAMETERs, declared after them, separately or with the attribute.
real function tsum(p)
  integer n
  parameter (n=4)
  real p(n), wid(n)
  data wid /1., 3., 10., 30./
  tsum = sum(p*wid)
end function

subroutine show(q, m)
  integer m
  integer, parameter :: k = 2
  real :: q(k, m)
  print *, shape(q), sum(q)
end subroutine

program dummy_bound_local_parameter
  implicit none
  real :: p(4) = [1., 2., 3., 4.], tsum
  real :: q(6) = [1., 2., 3., 4., 5., 6.]
  external show
  print *, tsum(p)
  call show(q, 3)
end program
