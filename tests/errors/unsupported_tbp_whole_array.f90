module m
type :: t
  integer :: v = 1
contains
  procedure :: get
end type t
contains
elemental integer function get(self)
  class(t), intent(in) :: self
  get = self%v
end function get
end module m
program p
use m
type(t) :: a(2)
print *, a%get()
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_tbp_whole_array.f90:16:12: error: type-bound procedures of arrays of objects are not supported yet; call it for each element
