! A copy of an array with elements not defined is not an error (see
! tests/programs/copy_partly_defined.f90), but a use of such an element
! afterwards is, reported with the name of the copy.
program copy_undefined_used
    implicit none
    real :: a(3), b(3)
    a(1:2) = 1.0
    b = a
    print *, b(1:2)
    print *, sum(b)
end program copy_undefined_used
! EXPECT-EXIT: 2
! EXPECT-STDERR: copy_undefined_used.f90:10:18: error: array element "b(3)" is used before it is defined
