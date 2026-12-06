! Every class of IEEE_VALUE and IEEE_CLASS, in both kinds and elementally,
! through ONLY and renames; IEEE_SELECTED_REAL_KIND as a kind.
program ieee_classes
use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_class, ieee_class_type, cls => ieee_signaling_nan, &
   ieee_quiet_nan, ieee_negative_inf, ieee_negative_normal, ieee_negative_denormal, ieee_negative_zero, &
   ieee_positive_zero, ieee_positive_denormal, ieee_positive_normal, ieee_positive_inf, ieee_other_value, &
   ieee_selected_real_kind, ieee_support_nan, isn => ieee_is_nan, operator(==), operator(/=)
implicit none
integer, parameter :: wp = ieee_selected_real_kind(15)
logical :: sn = .true.
real(wp) :: d
real :: x, v(11) = 0
type(ieee_class_type) :: cs(11)
integer :: i
cs = [cls, ieee_quiet_nan, ieee_negative_inf, ieee_negative_normal, ieee_negative_denormal, ieee_negative_zero, &
   ieee_positive_zero, ieee_positive_denormal, ieee_positive_normal, ieee_positive_inf, ieee_other_value]
do i = 1, 10
  v(i) = ieee_value(x, cs(i))
  d = ieee_value(d, cs(i))
  print *, i, v(i), d, ieee_class(v(i)) == cs(i)
end do
v(1:10) = ieee_value(x, cs(1:10))
print *, v(1:10)
print *, isn(v), wp, sn
print *, ieee_class(v(1:4)) == cs(1:4)
print '(4l2)', ieee_class(v(1:4)) /= cs(1:4)
end program ieee_classes
