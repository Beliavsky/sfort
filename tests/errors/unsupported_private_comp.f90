module m
type :: t
  integer, private :: secret = 1
  integer :: open = 2
end type t
contains
integer function peek(x)
  type(t), intent(in) :: x
  peek = x%secret
end function peek
end module m
program p
use m
type(t) :: x
print *, x%open, peek(x)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_private_comp.f90:3:3: error: PUBLIC and PRIVATE components are not supported yet
