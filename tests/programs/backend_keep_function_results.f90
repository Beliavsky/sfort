! SFORT-OPTIONS: --keep-function-results
! --keep-function-results: functions without RESULT written as they are
! (backend_function_results shows the default).
program backend_keep_function_results
  implicit none
  print *, sq(3.0)
contains
  real function sq(x)
    real, intent(in) :: x
    sq = x*x
  end function sq
end program backend_keep_function_results
! EMIT-CONTAINS: real function sq(x)
! EMIT-LACKS: sq_res
