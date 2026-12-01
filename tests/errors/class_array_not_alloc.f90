module m
    implicit none
    type :: t
        integer :: v = 0
    end type t
end module m
program p
    use m
    implicit none
    class(t) :: a(3)
    print *, 'x'
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: class_array_not_alloc.f90:10:17: error: CLASS variable "a" must be a dummy argument, ALLOCATABLE or a POINTER
