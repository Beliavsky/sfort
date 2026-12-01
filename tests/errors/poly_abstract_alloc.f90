module m
    implicit none
    type, abstract :: a
        integer :: v
    end type a
end module m
program p
    use m
    implicit none
    class(a), allocatable :: x
    allocate (x)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: poly_abstract_alloc.f90:11:15: error: cannot allocate an object of ABSTRACT type(a)
