module m
contains
recursive function f(n) result(r)
  integer, intent(in) :: n
  integer :: r
  integer, save :: calls = 0
  calls = calls + 1
  if (n <= 1) then
    r = calls
  else
    r = f(n - 1)
  end if
end function f
end module m
program p
use m
print *, f(3)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_save_recursive.f90:6:20: error: local variable "calls" of recursive function "f" cannot have an initializer or SAVE yet
