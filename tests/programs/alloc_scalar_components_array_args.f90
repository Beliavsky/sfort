module m
implicit none
type rec
   integer, allocatable :: age
   character(len=3) :: tag = 'abc'
end type
contains
subroutine show(a)
   type(rec), intent(in) :: a(:)
   integer :: i
   do i = 1, size(a)
      if (allocated(a(i)%age)) then
         print *, 'show', i, a(i)%age
      else
         print *, 'show', i, 'unallocated'
      end if
   end do
end subroutine
subroutine bump(a)
   type(rec), intent(inout) :: a(:)
   integer :: i
   do i = 1, size(a)
      if (allocated(a(i)%age)) then
         a(i)%age = a(i)%age + 100
      else
         a(i)%age = 0
      end if
   end do
end subroutine
subroutine reset(a)
   type(rec), intent(out) :: a(:)
   a(1)%age = 5
end subroutine
integer function total(a) result(t)
   type(rec), intent(in) :: a(:)
   t = a(1)%age * 2
end function
end module m
program t
use m
implicit none
type(rec) :: v(3), s
integer, allocatable :: k
v(2)%age = 4
call show(v)
call bump(v)
call show(v)
call reset(v)
call show(v)
print *, total(v)
s = v(1)
print *, s%age
v(1) = s
s%age = 1
print *, v(1)%age, s%age
k = 77
v(3) = rec(k, 'xyz')
print *, v(3)%age, v(3)%tag
call move_alloc(k, v(2)%age)
print *, allocated(k), v(2)%age
deallocate (v(2)%age)
print *, allocated(v(2)%age)
v = [rec(1), rec(2), rec(3)]
print *, v(1)%age, v(2)%age, v(3)%age
end program t
