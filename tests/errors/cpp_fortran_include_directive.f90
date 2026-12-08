program p
include 'cpp_fortran_include.inc'
end program p
! SFORT-OPTIONS: -cpp
! EXPECT-EXIT: 1
! EXPECT-STDERR: cpp_fortran_include.inc:2:1: error: a file named by INCLUDE is not preprocessed (gfortran ignores this line); use #include
