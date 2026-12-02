module m
type :: t
  integer :: v
end type t
interface operator(==)
  module procedure eq
end interface
contains
logical function eq(a, b)
  type(t), intent(in) :: a, b
  eq = a%v == b%v
end function eq
end module m
program p
use m
print *, t(1) == t(1), 1 < 2, 'a' .lt. 'b'
end program p
