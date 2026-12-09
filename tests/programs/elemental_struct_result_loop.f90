! An elemental function of derived type applied to an array in a loop (its
! hidden result array is allocated again on each pass).
module m
implicit none
type :: month_year
   integer :: month = 0, year = 0
end type month_year
contains
elemental function next_month(xx) result(yy)
type(month_year), intent(in) :: xx
type(month_year)             :: yy
yy%month = xx%month + 1
yy%year  = xx%year
end function next_month
end module m
program elemental_struct_result_loop
use m
implicit none
type(month_year) :: d(3)
integer :: j
d%month = [1, 2, 3]
do j = 1, 3
   d = next_month(d)
   print *, d%month
end do
end program elemental_struct_result_loop
