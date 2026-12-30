! SFORT-OPTIONS: --error-stop
! --error-stop: a STOP outside the main program written as ERROR STOP, the
! constant text printed just before it folded into its code, so that
! SAFE_SQRT may be PURE, a line of the message to a line of code; STOP 1
! too (gfortran's status for ERROR STOP with a message), blank lines at the
! ends of the message left out (RULE_CHECK); CHECK keeps its PRINT (it
! writes a variable) and its code; the main program's STOP stays, as does
! a STOP of no message or code in a procedure (FINISH), which ends the
! program normally. (FINISH's STOP ends this run.)
real function safe_sqrt(x)
  implicit none
  real, intent(in) :: x
  if (x < 0.0) then
    print *, 'safe_sqrt: negative argument'
    write (*, '(a)') 'giving up'
    stop
  end if
  safe_sqrt = sqrt(x)
end function safe_sqrt

subroutine check(n)
  implicit none
  integer, intent(in) :: n
  if (n < 0) then
    print *, 'bad n =', n
    stop 2
  end if
end subroutine check

subroutine rule_check(rule)
  implicit none
  integer, intent(in) :: rule
  if (rule < 1 .or. 12 < rule) then
    write (*, '(a)') ''
    write (*, '(a)') 'RULE_CHECK - Fatal error!'
    write (*, '(a)') '  Input value of RULE is not between 1 and 12.'
    stop 1
  end if
end subroutine rule_check

subroutine finish(n)
  implicit none
  integer, intent(in) :: n
  print *, 'done', n
  stop
end subroutine finish

program backend_error_stop
  implicit none
  real, external :: safe_sqrt
  print *, safe_sqrt(4.0)
  call check(1)
  call rule_check(3)
  call finish(4)
  stop
end program backend_error_stop
! EMIT-CONTAINS: pure function safe_sqrt(x) result(safe_sqrt_res)
! EMIT-CONTAINS: error stop 'safe_sqrt: negative argument'//new_line('a')// &
! EMIT-CONTAINS: error stop 'RULE_CHECK - Fatal error!'//new_line('a')// &
! EMIT-CONTAINS: '  Input value of RULE is not between 1 and 12.'
! EMIT-CONTAINS: pure subroutine rule_check
! EMIT-CONTAINS: print *, 'bad n =', n
! EMIT-CONTAINS: error stop 2
! EMIT-LACKS: print *, 'safe_sqrt: negative argument'
! EMIT-LACKS: pure subroutine check
! EMIT-LACKS: write (*, '(a)') ''
! EMIT-LACKS: error stop 1
! EMIT-CONTAINS: print *, 'done', n
