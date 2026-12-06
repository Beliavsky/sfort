module m8
contains
subroutine grow(x)
   integer, allocatable, intent(inout) :: x
   if (allocated(x)) then
      x = x * 10
   else
      x = 1
   end if
end subroutine
subroutine grow_arr(x)
   integer, allocatable, intent(inout) :: x(:)
   if (allocated(x)) then
      x = [x, 10]
   else
      x = [1]
   end if
end subroutine
end module
program t
use m8
type rec
   integer, allocatable :: age
   integer, allocatable :: list(:)
end type
type(rec) :: v(3)
v(1)%age = 3
call move_alloc(v(1)%age, v(2)%age)
print *, allocated(v(1)%age), v(2)%age
v(3)%age = 8
call move_alloc(v(3)%age, v(2)%age)
print *, allocated(v(3)%age), v(2)%age
call grow(v(2)%age)
call grow(v(1)%age)
print *, v(1)%age, v(2)%age
v(1)%list = [1, 2]
call move_alloc(v(1)%list, v(2)%list)
print *, allocated(v(1)%list), v(2)%list
call grow_arr(v(2)%list)
call grow_arr(v(3)%list)
print *, v(2)%list, v(3)%list
end program t
