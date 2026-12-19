! SFORT-OPTIONS: --error-stop
! --error-stop: a STOP outside the main program written as ERROR STOP, the
! constant text printed just before it folded into its code, so that
! SAFE_SQRT may be PURE; CHECK keeps its PRINT (it writes a variable) and
! its code; the main program's STOP stays. (No STOP is reached here.)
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

program backend_error_stop
  implicit none
  real, external :: safe_sqrt
  print *, safe_sqrt(4.0)
  call check(1)
  stop
end program backend_error_stop
! EMIT-CONTAINS: pure function safe_sqrt(x) result(safe_sqrt_res)
! EMIT-CONTAINS: error stop 'safe_sqrt: negative argument'//new_line('a')//'giving up'
! EMIT-CONTAINS: print *, 'bad n =', n
! EMIT-CONTAINS: error stop 2
! EMIT-LACKS: print *, 'safe_sqrt: negative argument'
! EMIT-LACKS: pure subroutine check
