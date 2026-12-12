! ASSOCIATE names for array elements and contiguous sections are those parts
! of the array: changes through either name are seen at once by the other.
program associate_part_alias
implicit none
integer :: v(4), m(3,3), i
integer, target :: t(4)
real :: r(-2:3, 0:2)
character(len=5) :: s(2)
v = [10, 20, 30, 40]
associate (w => v(2:3))
   w = w*10
   print *, w, v
   v(3) = 7
   print *, w
end associate
t = [10, 20, 30, 40]
associate (w => t(2:3))
   w = w + 1
   print *, w, t, lbound(w), ubound(w)
end associate
m = reshape([(i, i = 1, 9)], [3, 3])
associate (c => m(:, 2), d => m(:, 2:3))
   c = 0
   print *, m
   d(3, 2) = -9
   print *, c, m(3, 3)
end associate
associate (a => r, b => r(:, :))
   print *, lbound(a), lbound(b), shape(b)
end associate
associate (x => v(2), y => m(2, 1), z => s(2))
   x = 5
   print *, v
   v(2) = 6
   print *, x
   y = 50
   print *, m(:, 1)
   s = ['abcde', 'fghij']
   z = 'XY'
   print *, s, len(z)
   call bump(x)
   print *, v
end associate
! A strided section (a copy, assigned back on leaving).
associate (e => v(4:1:-2), f => m(2, :))
   e = [1, 2]
   f = -1
end associate
print *, v
print *, m
contains
subroutine bump(k)
integer, intent(inout) :: k
k = k + 100
end subroutine bump
end program associate_part_alias
