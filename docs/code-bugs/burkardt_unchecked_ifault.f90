! John Burkardt's asa006_test.f90:220 (and asa007_test.f90:234): CHOLESKY
! returns with IFAULT = 2 when the Hilbert matrix of order 11 is not
! positive definite to working precision, leaving the rest of U unset, and
! the test prints all of U without looking at IFAULT. A variable must be
! defined when it is referenced (F2018 19.6.6).
program burkardt_unchecked_ifault
  implicit none
  real :: u(3)
  integer :: ifault
  call factor ( u, ifault )
  print *, u(3)
end program burkardt_unchecked_ifault
subroutine factor ( u, ifault )
  implicit none
  real u(3)
  integer ifault
  u(1) = 1
  u(2) = 2
  ifault = 2
end subroutine factor
