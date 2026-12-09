! Arrays of structures that are not variables: an array constructor assigned
! to an ALLOCATABLE component, and a function's array result as an argument
! of a defined elemental operator.
module m
implicit none
type :: date_mdy
   integer :: month = 0, day = 0, year = 0
end type date_mdy
type :: frame
   character(len=8) :: title = ''
   type(date_mdy), allocatable :: dates(:)
end type frame
interface operator (<=)
   module procedure le
end interface
contains
elemental logical function le(a, b)
type(date_mdy), intent(in) :: a, b
le = a%year*10000 + a%month*100 + a%day <= b%year*10000 + b%month*100 + b%day
end function le
function first_dates(f) result(d)
type(frame), intent(in) :: f(:)
type(date_mdy) :: d(size(f))
integer :: i
do i = 1, size(f)
   d(i) = f(i)%dates(1)
end do
end function first_dates
end module m
program struct_array_values
use m
implicit none
type(frame) :: f, g(2)
type(date_mdy) :: d1
d1 = date_mdy(1, 1, 2000)
f%dates = [date_mdy(2, 3, 2001)]
f%dates = [d1, f%dates]
print *, size(f%dates), f%dates%year
g(1)%dates = [date_mdy(1, 1, 1999)]
g(2)%dates = [date_mdy(5, 5, 2005)]
print *, first_dates(g) <= d1
print *, count(first_dates(g) <= date_mdy(1, 1, 2010))
end program struct_array_values
