! fortran-bug-checks' checks/shim.f90:98, in its DBSPVN wrapper: when the
! arguments are not valid, "IWORK may be an unset variable of the caller"
! (its comment), and it still copies IWORK before the call (before = iwork)
! and logs iwork - before after it. DBSPCK (dbspck.f:262) passes an IWORK
! never set. A variable must be defined when it is referenced (F2018
! 19.6.6); the log records 0 whatever the garbage, so the result is right.
program fbc_shim_unset_iwork
  implicit none
  integer :: iwork
  call wrapper(iwork)
end program fbc_shim_unset_iwork
subroutine wrapper(iwork)
  implicit none
  integer iwork, before
  before = iwork
  print *, iwork - before
end subroutine wrapper
