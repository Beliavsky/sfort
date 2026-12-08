! A procedure of a gfortran module file with a CHARACTER argument: not
! callable from sfort yet, an error when called.
program main
use text_lib, only: count_blanks
implicit none
print *, count_blanks('a b c')
end program main
