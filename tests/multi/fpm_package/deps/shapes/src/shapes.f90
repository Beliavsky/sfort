module shapes
use units, only: square
implicit none
contains
pure real function square_area(side)
   real, intent(in) :: side
   square_area = square(side)
end function square_area
end module shapes
