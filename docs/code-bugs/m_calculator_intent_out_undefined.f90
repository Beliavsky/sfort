! M_calculator (urbanjost, commit b6bbc08): squeeze_ assigns its
! INTENT(OUT) argument ier only when it finds an error, and expression_
! reads the actual argument ierr after the call (src/M_calculator.f90:347).
! An INTENT(OUT) dummy becomes undefined on entry (F2018 8.5.10), so ierr
! is undefined there; gfortran happens to keep the value set before the
! call (ierr = 1).
program m_calculator_intent_out_undefined
  implicit none
  integer :: ierr
  ierr = 1                       ! "set status flag to message mode"
  call squeeze(ierr)
  if (ierr == -1) then           ! ierr is undefined here
    print *, 'error'
  else
    print *, 'ok', ierr
  end if
contains
  subroutine squeeze(ier)
    integer, intent(out) :: ier
    logical :: unmatched_quote
    unmatched_quote = .false.
    if (unmatched_quote) ier = -1
  end subroutine
end program
