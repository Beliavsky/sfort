! --dep scans a preprocessed file after preprocessing: only the USE in the
! branch taken counts.
program main
#ifdef __GFORTRAN__
use fast_m
#else
use slow_m
#endif
implicit none
print *, twice(21)
end program main
