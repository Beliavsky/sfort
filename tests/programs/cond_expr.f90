! Conditional expressions (F2023), (c ? a : b): scalars of each type, nested,
! CHARACTER alternatives of different lengths, a constant one, and only the
! chosen alternative evaluated. (gfortran 17 crashes on print *, (a < 0 ? -a : a),
! so that value is assigned first.)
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
program cond_expr
use cm
implicit none
real :: a, x, y
integer :: i, n
integer, parameter :: k = (2 > 1 ? 10 : 20)
real :: v(3) = [1, 2, 3], w(2) = [7, 8]
character(len=:), allocatable :: s
a = -2
x = (a < 0 ? -a : a)
print *, (a > 0.0 ? a : 0.0), x, k
do i = -1, 1
   print *, i, (i < 0 ? 'negative' : i == 0 ? 'zero' : 'positive')
end do
s = (a > 0 ? 'yes' : 'no')
print *, len(s), s
n = (a > 0 ? noisy(1) : noisy(2))
print *, n, calls
n = (.true. ? 5 : noisy(3))
print *, n, calls
x = 1
y = 2
print *, x
print *, merge(1, 2, (a > 0 ? .true. : .false.))
end program cond_expr
! (The backend: a conditional that is the whole right side assigns the
! variable in each branch; others go through a temporary.)
! EMIT-CONTAINS: x = -a
! EMIT-CONTAINS: s = 'yes'
! EMIT-CONTAINS: sfort_cond1 = a
! EMIT-LACKS: x = sfort_cond
