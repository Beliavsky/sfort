! OUT_OF_RANGE (F2018): REAL and INTEGER values against INTEGER and REAL
! molds of both kinds, ROUND=, NaN, elemental. (gfortran 17 gets two cases
! wrong, which are in out_of_range_gfortran_bugs instead.)
program out_of_range_intrinsic
use, intrinsic :: ieee_arithmetic
implicit none
real :: x = 3.0e9, y = -2.5, nan
double precision :: d = 1.0d300, e = 2147483647.5d0
integer(8) :: big = 3000000000_8
integer :: i4 = 7, k
nan = ieee_value(nan, ieee_quiet_nan)
print *, out_of_range(x, 1), out_of_range(dble(x), 1_8), out_of_range(y, 1)
print *, out_of_range(d, 1.0), out_of_range(d, 1d0), out_of_range(big, 1), out_of_range(i4, 1_8)
print *, out_of_range(e, 1), out_of_range(e, 1, .true.), out_of_range(e, 1, .false.)
print *, out_of_range(nan, 1), out_of_range(nan, 1.0), out_of_range(huge(1.0)*1.0d0, 1.0)
print *, out_of_range([1.0e10, 5.0, -1e20], 1), out_of_range([big, 5_8], 1)
print *, out_of_range(1.0e10, 1), out_of_range(300, 1)
do k = 1, 2
   print *, out_of_range(real(k, 8) * 2.0d9, 1)
end do
end program out_of_range_intrinsic
