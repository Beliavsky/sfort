module util
use, intrinsic :: ieee_arithmetic, only: ieee_class_type, ieee_class, ieee_value, ieee_is_nan, &
    ieee_quiet_nan, ieee_positive_inf, ieee_negative_inf, operator(.eq.), operator(/=)
implicit none
private :: ieee_positive_inf
type :: box
   integer :: v
end type
interface operator(==)
   module procedure same_len
end interface
contains
logical function same_len(a, b)
   type(box), intent(in) :: a, b
   same_len = a%v == b%v
end function
function cls(x) result(c)
   real, intent(in) :: x
   type(ieee_class_type) :: c
   c = ieee_class(x)
end function
logical function is_qnan(c)
   type(ieee_class_type), intent(in) :: c
   is_qnan = c == ieee_quiet_nan
end function
end module util

program p
use util
implicit none
real :: x
type(ieee_class_type), allocatable :: cs(:)
x = ieee_value(x, ieee_quiet_nan)
print *, is_qnan(cls(x)), is_qnan(cls(1.0)), box(1) == box(1), box(1) == box(2)
allocate (cs(2))
cs(1) = cls(x)
cs(2) = cls(ieee_value(x, ieee_negative_inf))
print *, cs == ieee_quiet_nan, cs /= ieee_quiet_nan, size(cs)
call inner()
contains
subroutine inner()
   print *, ieee_is_nan(x), ieee_is_nan([x, 1.0])
end subroutine
end program p
