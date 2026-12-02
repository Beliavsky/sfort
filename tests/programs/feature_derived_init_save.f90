module m
type :: t
  integer :: i = 0
  real :: x = 0
end type t
type(t), save :: s = t(1, 2.)
end module m
program p
use m
print *, s
end program p
