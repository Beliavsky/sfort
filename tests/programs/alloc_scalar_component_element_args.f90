module m10
contains
subroutine incr(x)
   integer, intent(inout) :: x
   x = x + 1
end subroutine
subroutine peek(x)
   integer, allocatable, intent(in) :: x
   print *, 'peek', allocated(x)
   if (allocated(x)) print *, x
end subroutine
subroutine drop(x)
   integer, allocatable, intent(inout) :: x
   deallocate (x)
end subroutine
subroutine makeit(x)
   integer, allocatable, intent(out) :: x
   x = 42
end subroutine
end module
program t
use m10
type rec
   integer, allocatable :: n
end type
type(rec) :: v(2)
v(1)%n = 5
call incr(v(1)%n)
call peek(v(1)%n)
call peek(v(2)%n)
call peek(v(1)%n)
call makeit(v(2)%n)
print *, v(1)%n, v(2)%n
call drop(v(1)%n)
print *, allocated(v(1)%n), v(2)%n
call makeit(v(2)%n)
print *, v(2)%n
end program t
