module report_m
use helpers, only: twice
use shapes, only: square_area
implicit none
include 'labels.inc'
contains
subroutine report(x)
   real, intent(in) :: x
   print *, label, twice(x) * SCALE, square_area(x)
end subroutine report
end module report_m
