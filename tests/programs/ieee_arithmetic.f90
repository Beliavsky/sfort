! IEEE_ARITHMETIC (Fortran 2003 and 2018): values, classes, inquiries and
! the functions of REAL arguments, as gfortran computes them.
program ieee_arith
use, intrinsic :: ieee_arithmetic
implicit none
real :: x, y, z(3), n
double precision :: d
type(ieee_class_type) :: c
type(ieee_round_type) :: r
x = ieee_value(x, ieee_quiet_nan)
y = ieee_value(y, ieee_positive_inf)
d = ieee_value(d, ieee_negative_inf)
print *, x, y, d
print *, ieee_is_nan(x), ieee_is_finite(y), ieee_is_negative(d), ieee_is_normal(1.0)
z = [1.0, x, -y]
print *, ieee_is_nan(z), ieee_is_finite(z)
c = ieee_class(-0.0)
print *, c == ieee_negative_zero, c /= ieee_positive_zero
print *, ieee_copy_sign(2.0, -1.0), ieee_next_after(1.0, 2.0), ieee_logb(8.0), ieee_scalb(1.5, 3)
print *, ieee_rem(5.0, 3.0), ieee_rem(5.0d0, 3.0), ieee_rint(2.5), ieee_rint(3.5)
print *, ieee_unordered(x, 1.0), ieee_signbit(-0.0)
print *, ieee_support_datatype(x), ieee_support_rounding(ieee_away), ieee_support_rounding(ieee_other), ieee_support_rounding(ieee_nearest, x)
print *, ieee_support_underflow_control(x), ieee_support_standard(), ieee_support_io(), ieee_support_denormal(d), ieee_support_subnormal()
print *, ieee_selected_real_kind(6), ieee_selected_real_kind(15, 300), ieee_selected_real_kind(40)
print *, ieee_fma(2.0, 3.0, 1.0), ieee_max_num(1.0, x), ieee_min_num(x, 2.0), ieee_max_num_mag(-3.0, 2.0), ieee_min_num_mag(-3.0, 2.0)
print *, ieee_quiet_eq(1.0, 1.0), ieee_quiet_lt(x, 1.0), ieee_signaling_ne(1.0, 2.0)
r = ieee_nearest
print *, r == ieee_nearest
print *, ieee_class(1.0) == ieee_positive_normal, ieee_class(tiny(1.0)/4) == ieee_positive_subnormal, ieee_positive_denormal == ieee_positive_subnormal
n = ieee_value(n, ieee_quiet_nan)
x = ieee_value(x, ieee_other_value)
print *, x
print *, ieee_quiet_ne(1.0,2.0), ieee_quiet_le(1.0,2.0), ieee_quiet_gt(1.0,2.0), ieee_quiet_ge(n,2.0)
print *, ieee_signaling_eq(1.0,2.0), ieee_signaling_lt(1.0,2.0), ieee_signaling_le(1.0,2.0), ieee_signaling_gt(1.0,2.0), ieee_signaling_ge(n,2.0)
print *, ieee_support_divide(), ieee_support_inf(x), ieee_support_nan(), ieee_support_sqrt(1d0), ieee_support_datatype()
print *, storage_size(r)
print *, ieee_rint(-2.5d0), ieee_logb(0.0), ieee_logb(n), ieee_scalb(1.0, 200), ieee_copy_sign(n, -1.0)
! (Not ieee_min_num(-0.0, 0.0): -0.0 with gfortran 16, 0.0 with 17.)
print *, ieee_max_num(n, n), ieee_max_num(-0.0, 0.0), ieee_min_num(-1.0, 0.0), ieee_next_after(1.0, 1.0d0+1d-12)
print *, ieee_rem(4.0d0, 2.0), ieee_rem(1.0, 0.0), ieee_logb(-ieee_value(x, ieee_positive_inf))
print *, ieee_support_rounding(ieee_to_zero), ieee_support_rounding(ieee_up, 1d0), ieee_support_rounding(ieee_down)
end program ieee_arith
