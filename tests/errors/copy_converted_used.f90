! A converted copy of an element not yet defined is not an error (see
! tests/programs/copy_converted_undefined.f90), but a use of it is,
! reported with the name of the copy.
program copy_converted_used
    implicit none
    real :: a(3)
    double precision :: b(3)
    a(1:2) = 1.0
    b = a
    print *, b(1:2)
    print *, sum(b)
end program copy_converted_used
! EXPECT-EXIT: 2
! EXPECT-STDERR: copy_converted_used.f90:11:18: error: array element "b(3)" is used before it is defined
