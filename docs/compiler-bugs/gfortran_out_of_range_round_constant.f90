! gfortran 17: OUT_OF_RANGE(2147483647.4d0, 1, .true.) gives T when the same
! program also has an OUT_OF_RANGE of a REAL(4) variable (alone it gives F).
! 2147483647.4 rounds to 2147483647, which fits an INTEGER(4). Expected: F F.
! With r DOUBLE PRECISION, gfortran is right. (Perhaps related to the REAL(4)
! bug in gfortran_out_of_range_real4.f90.)
program gfortran_out_of_range_round_constant
implicit none
real :: r
r = 2.0
print *, out_of_range(2147483647.4d0, 1, .true.), out_of_range(r, 1)
end program gfortran_out_of_range_round_constant
