! A non-abstract base type without components, extended and used polymorphically
module m
implicit none
type :: base
contains
  procedure :: describe => base_describe
end type base
type, extends(base) :: child
  integer :: n = 5
contains
  procedure :: describe => child_describe
end type child
contains
subroutine base_describe(this)
  class(base), intent(in) :: this
  print *, 'base'
end subroutine
subroutine child_describe(this)
  class(child), intent(in) :: this
  print *, 'child', this%n
end subroutine
function make() result(b)
  type(base) :: b
  b = base()
end function
subroutine show(x)
  class(base), intent(in) :: x
  call x%describe()
  select type (x)
  type is (child)
    print *, 'is child', x%n
  class default
    print *, 'default'
  end select
end subroutine
end module

program t
use m
implicit none
type(base) :: b, arr(2)
type(child) :: c
class(base), allocatable :: poly
b = make()
arr = b
call show(b)
call show(c)
allocate (child :: poly)
call show(poly)
deallocate (poly)
allocate (poly)
call show(poly)
write (*, '(i0,1x,i0)') 1, b, 2
end program
