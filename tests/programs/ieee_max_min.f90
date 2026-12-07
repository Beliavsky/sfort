! IEEE_MAX, IEEE_MIN, IEEE_MAX_MAG and IEEE_MIN_MAG (F2023): a NaN argument
! gives a NaN, and +0 is larger than -0. gfortran 17 does not have them;
! ifx gives the same values as ieee_max_min.out.
! BACKEND-SKIP: IEEE_MAX and IEEE_MIN (gfortran lacks them; the backend copies IEEE units as written)
program ieee_max_min
use, intrinsic :: ieee_arithmetic
implicit none
real :: a(6) = [1.0, -2.0, 0.0, -0.0, 3.0, -3.0], b(6) = [2.0, 1.0, -0.0, 0.0, -3.0, 3.0], nan
double precision :: d = 2.5d0, e = -7d0
integer :: i
nan = ieee_value(nan, ieee_quiet_nan)
do i = 1, 6
   print '(4f6.1, 4(1x, l1))', ieee_max(a(i), b(i)), ieee_min(a(i), b(i)), ieee_max_mag(a(i), b(i)), &
       ieee_min_mag(a(i), b(i)), ieee_signbit(ieee_max(a(i), b(i))), ieee_signbit(ieee_min(a(i), b(i))), &
       ieee_signbit(ieee_max_mag(a(i), b(i))), ieee_signbit(ieee_min_mag(a(i), b(i)))
end do
print *, ieee_is_nan(ieee_max(nan, 1.0)), ieee_is_nan(ieee_min(1.0, nan)), ieee_is_nan(ieee_max_mag(nan, 1.0)), &
         ieee_is_nan(ieee_max_num(nan, 1.0))
print *, ieee_max(d, e), ieee_min(d, e), ieee_max_mag(d, e), ieee_min_mag(d, e)
print *, ieee_max(a, b)
end program ieee_max_min
