! A CLASS(a) pointer variable pointing to a TARGET variable of an extension
! of a (the CLASS of the pointer, not of its handle, decides).
module m
type :: a
  integer :: v = 1
end type a
type, extends(a) :: b
end type b
end module m
program class_ptr_to_extension
use m
class(a), pointer :: q
type(b), target :: x
q => x
print *, q%v
end program class_ptr_to_extension
