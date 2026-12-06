! Derived types without components: assignment, constructors, extension, type-bound procedures, STORAGE_SIZE
module shapes
implicit none
type :: empty
end type empty
type, extends(empty) :: point
  real :: x = 0, y = 0
end type point
type :: counter
contains
  procedure, nopass :: hello
  procedure :: twice
end type counter
type :: tag_t
  private
end type tag_t
contains
subroutine hello()
  print *, 'hello'
end subroutine hello
integer function twice(this, n)
  class(counter), intent(in) :: this
  integer, intent(in) :: n
  twice = 2*n
end function twice
subroutine take(e)
  type(empty), intent(in) :: e
  print *, 'took an empty, storage size', storage_size(e)
end subroutine take
end module shapes

program t
use shapes
implicit none
type(empty) :: e, f, arr(3)
type(point) :: p
type(counter) :: c
type(tag_t) :: g
e = empty()
f = e
arr = [empty(), empty(), empty()]
arr(2) = e
p = point(1.0, 2.0)
print *, p%x, p%y, size(arr)
call take(e)
call take(p%empty)
call c%hello()
print *, c%twice(21)
print *, storage_size(c), storage_size(arr)
end program
