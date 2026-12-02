module m
contains
function f(x) result(r)
  integer, intent(inout) :: x
  integer :: r
  x = x + 1; r = x
end function f
end module m
program p
use m
integer :: k = 1, j
j = f(k)
print *, j, k
end program p
