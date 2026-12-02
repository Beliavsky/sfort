! Lines after an INCLUDE keep their own line numbers.
program p
    implicit none
    include 'include_files/bad_index.inc'
    print *, undefined_after
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: include_after_error.f90:5:14: error: undeclared variable "undefined_after"
