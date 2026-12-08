module statistics
use working_kinds, only: wp
implicit none
contains
pure real(wp) function mean(x)
   real(wp), intent(in) :: x(:)
   mean = sum(x) / size(x)
end function mean
end module statistics
