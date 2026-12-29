! y = x converted (here INTEGER to REAL(8)) with x not yet defined leaves y
! not defined, an error where y is used.
program copy_converted_scalar
    implicit none
    integer :: i
    double precision :: d
    d = i
    print *, d + 1
end program copy_converted_scalar
! EXPECT-EXIT: 2
! EXPECT-STDERR: copy_converted_scalar.f90:8:16: error: variable "d" is used before it is defined
