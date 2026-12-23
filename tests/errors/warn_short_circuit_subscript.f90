! -Wshort-circuit: a subscript tested in the first operand of .OR. and used in
! the second; and PRESENT in .AND.
program warn_short_circuit_subscript
  implicit none
  integer :: a(3) = [1, 2, 3], i
  i = 4
  if (i > 3 .or. a(i) == 0) print *, 'out'
  call show()
contains
  subroutine show(b)
    integer, intent(in), optional :: b
    if (present(b) .and. b > 0) print *, b
  end subroutine show
end program warn_short_circuit_subscript
! SFORT-OPTIONS: -Wshort-circuit
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_short_circuit_subscript.f90:7:13: warning: the second operand of .OR. uses "i" as a subscript, which the first tests: Fortran may evaluate both operands; nest IF statements instead [-Wshort-circuit]
