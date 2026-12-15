! gfortran's extension BACKTRACE: the active calls on standard error (not
! compared); the program goes on. PolyCon calls it under #ifdef __GFORTRAN__.
module m
  implicit none
contains
  recursive subroutine inner(n)
    integer, intent(in) :: n
    if (n > 1) then
      call inner(n - 1)
    else
      call backtrace
    end if
  end subroutine
end module
program backtrace_extension
  use m
  implicit none
  print *, 'before'
  call inner(2)
  print *, 'after'
end program
