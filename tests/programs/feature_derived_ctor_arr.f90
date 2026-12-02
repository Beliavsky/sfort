module m
type :: pt
  integer :: x = 0
end type pt
end module m
program p
use m
type(pt) :: a(3)
integer :: i
a = [pt(1), (pt(i), i = 2, 3)]
print *, a
end program p
