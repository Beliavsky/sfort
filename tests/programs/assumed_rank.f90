! Assumed-rank dummies (F2018), x(..): scalars and arrays of any rank (and
! sections, and constants) as actual arguments, RANK, SIZE, SHAPE and the
! bounds of them, SELECT RANK (with an associate name, RANK DEFAULT), changes
! through INTENT(INOUT) seen by the caller, and passing one on.
module m
implicit none
contains
subroutine info(x)
   real, intent(in) :: x(..)
   print *, 'rank', rank(x), 'size', size(x), 'shape', shape(x)
   select rank (x)
   rank (0)
      print *, 'scalar', x
   rank (1)
      print *, 'vector', x, sum(x), lbound(x), ubound(x)
   rank (2)
      print *, 'matrix', x(2, :), size(x, 1)
   rank default
      print *, 'rank', rank(x), 'elements', size(x)
   end select
end subroutine
subroutine zero(x)
   real, intent(inout) :: x(..)
   select rank (y => x)
   rank (0)
      y = 0
   rank (1)
      y(1) = -1
   rank (2)
      y = 7
   end select
end subroutine
integer function count_elems(x) result(n)
   integer, intent(in) :: x(..)
   n = size(x)
end function
subroutine relay(x)
   real, intent(in) :: x(..)
   call info(x)
end subroutine
end module m
program assumed_rank
use m
implicit none
real :: s, v(3), a(2, 2), c(2, 1, 2)
integer :: iv(5)
s = 2.5
v = [1, 2, 3]
a = reshape([1, 2, 3, 4], [2, 2])
c = 4
iv = 1
call info(s)
call info(v)
call info(a)
call info(c)
call info(v(1:3:2))
call info(3.0)
call zero(s)
call zero(v)
call zero(a)
print *, s, v, a
print *, count_elems(iv), count_elems(5)
call relay(a)
end program assumed_rank
