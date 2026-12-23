! -Wimplicit-save: an initializer gives a procedure's variable SAVE, so it is
! not reset on each call; SAVE stated, or a PARAMETER, is not reported.
program warn_implicit_save
  implicit none
  call count_calls()
  call count_calls()
contains
  subroutine count_calls()
    integer :: calls = 0
    integer, save :: kept = 0
    integer, parameter :: step = 1
    calls = calls + step
    kept = kept + step
    print *, calls, kept
  end subroutine count_calls
end program warn_implicit_save
! SFORT-OPTIONS: -Wimplicit-save
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_implicit_save.f90:9:16: warning: "calls" has the SAVE attribute from its initializer: it keeps its value between calls, and is not initialized again on each call [-Wimplicit-save]
