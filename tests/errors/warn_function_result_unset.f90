! -Wintent-out-unset: a function result no path sets (gfortran's
! -Wreturn-type message).
program warn_function_result_unset
  implicit none
  print *, sign_of(2)
contains
  integer function sign_of(n)
    integer, intent(in) :: n
    if (n > 0) print *, 'positive'
  end function sign_of
end program warn_function_result_unset
! SFORT-OPTIONS: --check -Wintent-out-unset
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_function_result_unset.f90:7:3: warning: return value of function "sign_of" not set [-Wintent-out-unset]
