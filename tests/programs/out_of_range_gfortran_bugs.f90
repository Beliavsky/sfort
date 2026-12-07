! OUT_OF_RANGE where gfortran 17 is wrong: at run time it calls every
! REAL(4) value out of range for INTEGER(8), and in a program that also has
! an OUT_OF_RANGE of a REAL(4) variable it gets ROUND=.true. of constants
! wrong. sfort gives the standard's
! answers, as ifx does too, in out_of_range_gfortran_bugs.out. See
! docs/compiler-bugs.md.
! BACKEND-SKIP: gfortran gets these wrong
program out_of_range_gfortran_bugs
implicit none
real :: x(4) = [5.0, 3.0e9, -3.0e9, 1.0e19]
integer :: i
do i = 1, 4
   print *, x(i), out_of_range(x(i), 1_8), out_of_range(x(i), 1_8, .true.)
end do
print *, out_of_range(2147483647.4d0, 1, .true.), out_of_range(-2147483648.6d0, 1, .true.), &
         out_of_range(2147483647.5d0, 1, .true.), out_of_range(-2147483648.4d0, 1, .true.)
end program out_of_range_gfortran_bugs
