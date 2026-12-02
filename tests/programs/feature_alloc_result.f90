module m
contains
function f(n) result(r)
  integer, intent(in) :: n
  integer, allocatable :: r(:)
  allocate (r(n)); r = 7
end function f
end module m
program p
use m
print *, f(3)
end program p
