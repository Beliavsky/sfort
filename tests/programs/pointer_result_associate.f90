module m
real, target :: t(3) = [1., 2., 3.]
contains
function g() result(r)
  real, pointer :: r(:)
  r => t
end function g
function h(n) result(r)
  integer, intent(in) :: n
  real, pointer :: r(:)
  r => null()
  if (n > 0) then
     allocate (r(n))
     r = 7
  end if
end function h
end module m
program p
use m
real, pointer :: q(:)
print *, g()
print *, sum(g())
q => h(2)
print *, associated(q), q
q => h(0)
print *, associated(q)
end program p
