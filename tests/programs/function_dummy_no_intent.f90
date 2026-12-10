! Dummy arguments of a function without INTENT: one the function changes (an
! error code) is passed back, as a subroutine's is; others are INTENT(IN),
! so the same variable may be given twice.
module fm
implicit none
contains
double precision function s2v(chars, ierr)
character(len=*), intent(in) :: chars
integer, optional :: ierr
integer :: ierr_local
read (chars, *, iostat=ierr_local) s2v
if (ierr_local /= 0) s2v = 0
if (present(ierr)) ierr = ierr_local
end function s2v
real function dist(a, b)
real :: a(:), b(:)
dist = sqrt(sum((a - b)**2))
end function dist
integer function bump(k)
integer :: k
call incr(k)
bump = k
end function bump
subroutine incr(k)
integer, intent(in out) :: k
k = k + 1
end subroutine incr
end module fm
program function_dummy_no_intent
use fm
implicit none
integer :: ie, n
real :: x(3) = [1.0, 2.0, 3.0]
double precision :: v
v = s2v('2.5', ie)
print *, v, ie
v = s2v('abc', ie)
print *, v, ie /= 0
print *, s2v('7')
print *, dist(x, x), dist(x, 2*x)
n = 4
print *, bump(n) + 0, n
end program function_dummy_no_intent
