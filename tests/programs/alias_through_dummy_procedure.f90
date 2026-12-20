! A variable passed twice, for two dummies without INTENT that the
! procedure does not change, only passes on to its dummy procedure (as
! MINPACK's CALL LMDER1(FCN, M, N, ..., FJAC, M, ...) in John Burkardt's
! test_nls_test): not an aliasing error, since neither is changed.
program alias_through_dummy_procedure
  implicit none
  integer m
  external show
  m = 2
  call outer ( show, m, m )
  call inner ( show, m, m )
end program alias_through_dummy_procedure
subroutine outer ( fcn, m, ld )
  implicit none
  external fcn
  integer m, ld
  call inner ( fcn, m, ld )
end subroutine outer
subroutine inner ( fcn, m, ld )
  implicit none
  external fcn
  integer m, ld
  call fcn ( m, ld )
end subroutine inner
subroutine show ( m, ld )
  implicit none
  integer m, ld
  print *, m, ld
end subroutine show
