program p
    implicit none
    class(*), allocatable :: x
    allocate (x)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: any_alloc_no_type.f90:4:15: error: ALLOCATE of CLASS(*) "x" needs a type or SOURCE=
