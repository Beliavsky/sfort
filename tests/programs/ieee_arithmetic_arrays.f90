module m
use, intrinsic :: ieee_arithmetic
implicit none
type :: rec
   type(ieee_class_type) :: c = ieee_positive_zero
   real :: v = 0
end type
contains
elemental function safe_div(a, b) result(r)
   real, intent(in) :: a, b
   real :: r
   if (b == 0) then
      r = ieee_value(r, ieee_quiet_nan)
   else
      r = a / b
   end if
end function
function classify(x) result(s)
   real(kind(1d0)), intent(in) :: x
   character(len=16) :: s
   type(ieee_class_type) :: c
   c = ieee_class(x)
   if (c == ieee_quiet_nan) then
      s = 'quiet nan'
   else if (c == ieee_negative_inf .or. c == ieee_positive_inf) then
      s = 'infinite'
   else if (c == ieee_negative_subnormal .or. c == ieee_positive_denormal) then
      s = 'subnormal'
   else if (c == ieee_negative_zero .or. c == ieee_positive_zero) then
      s = 'zero'
   else
      s = 'normal'
   end if
end function
end module m

program p
use m
use, intrinsic :: ieee_arithmetic, only: isnan => ieee_is_nan, fin => ieee_is_finite
implicit none
real :: a(5), b(5), r(5)
double precision :: d(6)
type(rec) :: t
type(ieee_class_type) :: cs(3)
integer :: i
a = [1.0, 2.0, 3.0, 4.0, 5.0]
b = [1.0, 0.0, 2.0, 0.0, 4.0]
r = safe_div(a, b)
print '(5f8.3)', r
print *, isnan(r), count(isnan(r)), any(.not. fin(r))
print *, pack(r, .not. isnan(r))
where (isnan(r)) r = -1
print '(5f8.3)', r
d = [0d0, -0d0, 1d0, tiny(1d0)/8, ieee_value(1d0, ieee_negative_inf), ieee_value(1d0, ieee_quiet_nan)]
do i = 1, 6
   print '(i2,1x,a)', i, trim(classify(d(i)))
end do
print *, t%c == ieee_positive_zero, t%v
t%c = ieee_class(-1.0)
print *, t%c == ieee_negative_normal
cs = ieee_class([1.0, -0.0, ieee_value(1.0, ieee_positive_inf)])
print *, cs == ieee_positive_normal, cs /= ieee_positive_inf
print *, ieee_copy_sign(x=3.0, y=-0.0), ieee_scalb(i=2, x=1.0d0), ieee_next_after(y=0.0, x=1.0)
print *, ieee_rem(10.0, 4.0), ieee_logb(1024.0d0), ieee_rint(x=-0.5)
print *, ieee_is_normal(tiny(1.0)), ieee_is_normal(tiny(1.0)/2), ieee_is_negative(-0.0), ieee_is_negative(0.0)
print *, ieee_unordered(1.0d0, ieee_value(1.0, ieee_quiet_nan))
print *, ieee_support_nan(r), ieee_support_inf(), ieee_support_rounding(ieee_nearest)
print *, ieee_selected_real_kind(p=10), ieee_selected_real_kind(r=40), ieee_selected_real_kind(3, radix=10)
print *, ieee_fma(1.0e8, 1.0e8, -1.0e16), 1.0e8*1.0e8 - 1.0e16
print *, ieee_min_num_mag(-2.0d0, 1.0d0), ieee_max_num_mag(-2.0d0, 1.0d0)
print *, ieee_quiet_lt(1.0, 2.0), ieee_signaling_ge(2.0d0, 2.0d0)
print *, ieee_scalb(1.0, 300), ieee_scalb(1.0, -160), ieee_next_after(0.0, -1.0)
end program p
