module m
type :: t
  integer :: v = 1
contains
  procedure :: get
end type t
contains
integer function get(self)
  class(t), intent(in) :: self
  get = self%v
end function get
end module m
program p
use m
type(t) :: a(2)
a(2)%v = 5
print *, a(2)%get()
end program p
