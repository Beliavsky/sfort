! gfortran 17 with -std=f2003 accepts an unlimited format item, *( ), which
! is Fortran 2008. Expected: an error with -std=f2003 (sfort -std=f2003
! gives one); gfortran compiles it and prints 1 2 3.
program gfortran_std_unlimited_format
implicit none
write (*, '(*(i0, 1x))') 1, 2, 3
end program gfortran_std_unlimited_format
