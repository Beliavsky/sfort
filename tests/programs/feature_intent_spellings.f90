module m
contains
subroutine s(a, b)
  integer, intent(in out) :: a
  integer, intent(out) :: b
  a = a + 1; b = 2
end subroutine s
end module m
program p
use m
integer :: x = 1, y
call s(x, y)
print *, x, y
end program p
