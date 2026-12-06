! Elemental IEEE_ARITHMETIC functions of arrays, with keywords.
program ieee_elemental
use, intrinsic :: ieee_arithmetic
implicit none
real :: a(4) = [1.0, -2.0, 0.0, 3.5], b(4) = [-1.0, 1.0, -1.0, 2.0]
double precision :: m(2,2)
print *, ieee_copy_sign(x=a, y=-1.0)
print *, ieee_copy_sign(a, b), ieee_rem(a, b)
print *, ieee_scalb(a, [1, 2, 3, 4]), ieee_logb(a)
print *, ieee_is_negative(ieee_copy_sign(a, b))
m = reshape([1d0, -0d0, 4d0, 1d300], [2, 2])
print *, ieee_class(m * 1d10) == ieee_positive_inf
print *, ieee_fma(a, b, 1.0), ieee_max_num(a, b), ieee_next_after(a, 0.0)
print *, ieee_quiet_eq(a, b), ieee_rint(a / 3)
print *, sum(ieee_logb(abs(a) + 1)), maxval(ieee_scalb(a, 2))
end program ieee_elemental
