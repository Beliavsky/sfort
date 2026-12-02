program p
    implicit none
    type :: v
        real, allocatable :: x(:)
    end type v
    type(v) :: a(3)
    print *, a(1:2)%x(1)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ragged_section.f90:7:16: error: a section of an array of structures with ALLOCATABLE components is not supported yet; use one element at a time
