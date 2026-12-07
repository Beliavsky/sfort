! Dummy arguments with assumed LEN type parameters, type(matrix(8, *, *)):
! one procedure for objects of any size, whose components take their shapes
! and lengths from the actual argument, and x%n its value.
module mats
implicit none
type :: matrix(k, n, m)
   integer, kind :: k = 8
   integer, len :: n, m
   real(k) :: a(n, m)
   character(len=n) :: tag
end type
contains
subroutine show(x)
   type(matrix(8, *, *)), intent(in) :: x
   integer :: i
   print *, 'show', x%n, x%m, shape(x%a), len(x%tag), '[', x%tag, ']'
   do i = 1, x%n
      print '(*(f6.1))', x%a(i, :)
   end do
end subroutine
subroutine scale(x, f)
   type(matrix(8, *, *)), intent(inout) :: x
   real(8), intent(in) :: f
   x%a = x%a * f
   x%tag(1:1) = 'S'
end subroutine
real(8) function total(x)
   type(matrix(8, m=*, n=*)), intent(in) :: x
   total = sum(x%a)
end function
end module mats
program pdt_assumed
use mats
implicit none
type(matrix(8, 2, 3)) :: p
type(matrix(n=3, m=1)) :: q
p%a = reshape([1, 2, 3, 4, 5, 6], [2, 3])
p%tag = 'pq'
q%a(:, 1) = [7, 8, 9]
q%tag = 'abc'
call show(p)
call show(q)
call scale(q, 2d0)
call show(q)
print *, total(p), total(q), p%n, q%m
end program pdt_assumed
