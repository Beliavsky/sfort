! -finit-local-zero sets local variables, not memory that ALLOCATE gives,
! as in gfortran: reading an element never set is still an error.
program finit_allocated_undefined
    implicit none
    integer :: n
    real, allocatable :: a(:)
    allocate (a(3))
    a(1) = n
    print *, a(1), a(2)
end program finit_allocated_undefined
! SFORT-OPTIONS: -finit-local-zero
! EXPECT-EXIT: 2
! EXPECT-STDERR: finit_allocated_undefined.f90:9:20: error: array element "a(2)" is used before it is defined
