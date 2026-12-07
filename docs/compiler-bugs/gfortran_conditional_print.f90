! gfortran 17: a conditional expression (F2023) whose chosen alternative is an
! expression, written directly by PRINT, crashes the program (SIGSEGV).
! Expected: 2.00000000. Assigning it to a variable first works.
program gfortran_conditional_print
implicit none
real :: a = -2
print *, (a < 0 ? -a : a)
end program gfortran_conditional_print
