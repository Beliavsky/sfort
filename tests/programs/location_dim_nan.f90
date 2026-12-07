! NaNs in MAXLOC and MINLOC with DIM=.
program location_dim_nan
use, intrinsic :: ieee_arithmetic
implicit none
real :: r(2,3), nan
nan = ieee_value(nan, ieee_quiet_nan)
r = reshape([nan, nan, nan, 2., 1., nan], [2, 3])
print *, maxloc(r, dim=1), minloc(r, dim=1), maxloc(r, dim=2), minloc(r, dim=2, mask=.false.)
print *, maxloc(r, dim=1, mask=r > 0)
end program location_dim_nan
