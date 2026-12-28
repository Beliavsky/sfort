! y = x with x not defined copies that it is not defined: the error comes
! where y is used.
program copy_undefined_scalar
    implicit none
    integer :: x, y
    y = x
    print *, 'copied'
    print *, y + 1
end program copy_undefined_scalar
! EXPECT-EXIT: 2
! EXPECT-STDERR: copy_undefined_scalar.f90:8:16: error: variable "y" is used before it is defined
