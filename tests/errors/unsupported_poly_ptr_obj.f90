module m
type :: a
  integer :: v = 1
end type a
type, extends(a) :: b
end type b
end module m
program p
use m
class(a), pointer :: q
type(b), target :: x
q => x
print *, q%v
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_poly_ptr_obj.f90:12:6: error: pointing to a type(b) variable is not supported yet; only to objects allocated through pointers
