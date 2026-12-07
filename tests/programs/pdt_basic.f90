! Parameterized derived types (F2003) with constant parameters: KIND and LEN
! parameters, defaults, keywords, type parameter inquiries, dummies, and
! assignment between objects of the same instance.
module mats
implicit none
integer, parameter :: dp = kind(1.0d0)
type :: matrix(k, rows, cols)
   integer, kind :: k = dp
   integer, len :: rows, cols
   real(k) :: a(rows, cols)
   character(len=rows) :: tag
end type
contains
subroutine show(m)
   type(matrix(dp, 2, 3)), intent(in) :: m
   print *, m%rows, m%cols, kind(m%a), shape(m%a), m%tag
   print '(3f6.2)', transpose(m%a)
end subroutine
end module mats

program pdt_basic
use mats
implicit none
type(matrix(dp, 2, 3)) :: x
type(matrix(cols=3, rows=2)) :: z
integer :: i
x%a = reshape([(real(i, dp), i = 1, 6)], [2, 3])
x%tag = 'ab'
call show(x)
z = x
z%a(1, 1) = -1
z%tag = 'zz'
call show(z)
print *, x%k, z%k, size(z%a, 2), z%tag
end program pdt_basic
