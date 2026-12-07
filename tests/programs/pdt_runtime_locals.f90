! Local variables of parameterized types whose LEN parameters are known only
! at run time (dummy arguments, expressions of them): array components and
! CHARACTER lengths sized on entry, x%n their values.
module mats
implicit none
type :: matrix(k, n, m)
   integer, kind :: k = 8
   integer, len :: n, m
   real(k) :: a(n, m)
   character(len=n) :: tag
   character(len=m) :: names(n)
   integer :: count = 0
end type
contains
subroutine work(n, m)
   integer, intent(in) :: n, m
   type(matrix(8, n, m + 1)) :: x, y
   type(matrix(4, 2, m)) :: z
   x%a = 1
   x%tag = 'abcdefgh'
   x%names = 'xyzw'
   print *, x%n, x%m, size(x%a), '[', x%tag, '] [', x%names(1), ']', x%count
   y = x
   y%a(1, 1) = 5
   print *, sum(x%a), sum(y%a), y%tag
   print *, z%n, z%m, shape(z%a), kind(z%a)
end subroutine
end module mats
program pdt_runtime_locals
use mats
call work(2, 3)
call work(4, 1)
end program pdt_runtime_locals
