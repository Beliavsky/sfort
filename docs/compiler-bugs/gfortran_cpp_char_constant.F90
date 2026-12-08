! gfortran 17: a character constant in #if crashes the compiler
! ("internal compiler error: Segmentation fault"). In C, 'A' is 65, so this
! prints "yes" (sfort does).
program gfortran_cpp_char_constant
#if 'A' == 65
print *, 'yes'
#else
print *, 'no'
#endif
end program gfortran_cpp_char_constant
