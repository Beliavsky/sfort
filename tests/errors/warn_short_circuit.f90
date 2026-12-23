! -Wshort-circuit: Fortran may evaluate both operands of .AND., so testing
! ALLOCATED in one does not protect SIZE in the other. Nested IFs do.
program warn_short_circuit
  implicit none
  real, allocatable :: a(:)
  if (allocated(a)) then
    if (size(a) > 0) print *, 'nested'
  end if
  if (allocated(a) .and. size(a) > 0) print *, 'both'
  print *, 'done'
end program warn_short_circuit
! SFORT-OPTIONS: -Wshort-circuit
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_short_circuit.f90:9:20: warning: the second operand of .AND. uses "a", which the first tests with ALLOCATED: Fortran may evaluate both operands; nest IF statements instead [-Wshort-circuit]
