! Structure constructors of parameterized derived types: t(params)(components),
! by position and keyword, and t(components) when every parameter has a
! default. gfortran 17 rejects pair (a KIND parameter in the kind of a
! component with a default value: "Cannot convert INTEGER(4) to INTEGER(0)"),
! so the expected output, checked with ifx 2025, is in pdt_constructors.out.
module mats
implicit none
type :: matrix(k, n)
   integer, kind :: k = 8
   integer, len :: n
   real(k) :: a(n)
   character(len=n) :: tag
end type
type :: pair(k)
   integer, kind :: k = 4
   integer(k) :: x = 1, y = 2
end type
end module mats
program pdt_constructors
use mats
implicit none
type(matrix(8, 3)) :: m
type(matrix(4, 2)) :: s
type(pair) :: p
type(pair(8)) :: q
m = matrix(8, 3)([1d0, 2d0, 3d0], 'abc')
print *, m%a, m%tag, m%n
s = matrix(n=2, k=4)(tag='xy', a=[5.0, 6.0])
print *, s%a, s%tag, kind(s%a)
p = pair(x=7)
print *, p%x, p%y, kind(p%x)
q = pair(8)(huge(1_8), -1)
print *, q, kind(q%y)
end program pdt_constructors
