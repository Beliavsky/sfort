module m5
implicit none
type rec
   integer, allocatable :: age(:)
end type
contains
subroutine reset(a)
   type(rec), intent(out) :: a(:)
   a(1)%age = [5]
end subroutine
end module m5
program t
use m5
type(rec) :: v(3)
integer, allocatable :: k(:)
v(2)%age = [4]
call reset(v)
print *, allocated(v(2)%age)
k = [77]
call move_alloc(k, v(3)%age)
print *, allocated(k), v(3)%age
end program t
