! Conditional expressions (F2023) whose alternatives are arrays (of different
! shapes), in array expressions, and conditional arguments: variables passed
! to INTENT(INOUT) dummies and .NIL. for absent OPTIONAL ones. gfortran 17
! supports none of these, so the expected output, whose values rfortran
! gives too, is in cond_expr_arrays_args.out.
module cm
implicit none
integer :: calls = 0
contains
integer function noisy(k)
   integer, intent(in) :: k
   calls = calls + 1
   noisy = k
end function
subroutine bump(x, by)
   real, intent(inout) :: x
   real, intent(in), optional :: by
   if (present(by)) then
      x = x + by
   else
      x = x + 1000
   end if
end subroutine
subroutine show(n, tag)
   integer, intent(in) :: n
   character(*), intent(in), optional :: tag
   if (present(tag)) then
      print *, 'show', n, tag
   else
      print *, 'show', n, 'no tag'
   end if
end subroutine
end module cm
program cond_expr_arrays_args
use cm
implicit none
real :: a, x, y
integer :: i, n
integer, parameter :: k = (2 > 1 ? 10 : 20)
real :: v(3) = [1, 2, 3], w(2) = [7, 8]
real, allocatable :: r(:)
character(len=:), allocatable :: s
a = -2
print *, (a > 0.0 ? a : 0.0), (a < 0 ? -a : a), k
do i = -1, 1
   print *, i, (i < 0 ? 'negative' : i == 0 ? 'zero' : 'positive')
end do
s = (a > 0 ? 'yes' : 'no')
print *, len(s), s
n = (a > 0 ? noisy(1) : noisy(2))
print *, n, calls
n = (.true. ? 5 : noisy(3))
print *, n, calls
r = (a > 0 ? v : w)
print *, size(r), r
r = (a < 0 ? v(2:3) : w) * 2 + 1
print *, r
print *, sum((a < 0 ? v : v * 10))
x = 1
y = 2
call bump((a > 0 ? x : y))
print *, x, y
call bump((a < 0 ? x : y), (a < 0 ? 5.0 : .nil.))
print *, x, y
call bump(x, by=(a > 0 ? 1.0 : .nil.))
print *, x
call show(3, (a > 0 ? 'pos' : .nil.))
call show((a < 0 ? 4 : 5), (a < 0 ? 'neg' : .nil.))
print *, merge(1, 2, (a > 0 ? .true. : .false.))
end program cond_expr_arrays_args
