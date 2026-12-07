! Assumed LEN type parameters: a CHARACTER component keeps the actual's length
! (assignments are truncated to it); whole objects as output items, built by
! a constructor and assigned (the LEN parameters are not output items).
module mats
implicit none
type :: matrix(n)
   integer, len :: n
   integer :: a(n)
   character(len=n) :: tag
end type
contains
subroutine fill(x)
   type(matrix(*)), intent(inout) :: x
   x%tag = 'hello world'
   x%a = x%n
end subroutine
end module mats
program pdt_assumed_chars
use mats
implicit none
type(matrix(2)) :: p, r
type(matrix(4)) :: q
call fill(p)
call fill(q)
print *, p
print *, q
r = matrix(2)([5, 6], 'xy')
print *, r, r%n
p = r
print *, p
end program pdt_assumed_chars
