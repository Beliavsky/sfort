! gfortran 17: at run time, OUT_OF_RANGE says every REAL(4) value is out of
! range for INTEGER(8). Expected: F F T. (A constant argument is folded
! correctly.)
program gfortran_out_of_range_real4
implicit none
real :: x(3) = [5.0, -3.0e9, 1.0e19]
print *, out_of_range(x, 1_8)
end program gfortran_out_of_range_real4
