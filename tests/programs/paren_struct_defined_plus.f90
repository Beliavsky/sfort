! A parenthesized array of derived type, (x), passed as an argument where a
! defined operator(+) for the type exists (parentheses are not a unary +).
module m
implicit none
type :: date_mdy
   integer :: day = 0
end type date_mdy
interface operator (+)
   module procedure add_mdy
end interface
contains
elemental function add_mdy(a, n) result(b)
type(date_mdy), intent(in) :: a
integer, intent(in) :: n
type(date_mdy) :: b
b%day = a%day + n
end function add_mdy
function most(a, b) result(c)
type(date_mdy), intent(in) :: a(:), b(:)
type(date_mdy), allocatable :: c(:)
c = [a, b]
end function most
end module m
program paren_struct_defined_plus
use m
implicit none
type(date_mdy), allocatable :: dates(:)
dates = [date_mdy(1), date_mdy(2)]
dates = most((dates), dates + 10)
print *, size(dates), dates%day
end program paren_struct_defined_plus
