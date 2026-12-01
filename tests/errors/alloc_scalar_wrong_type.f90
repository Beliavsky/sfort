module m
    implicit none
    type :: t
        integer :: v = 0
    end type t
    type, extends(t) :: u
        integer :: w = 0
    end type u
end module m
program p
    use m
    implicit none
    type(t), allocatable :: a
    a = u(1, 2)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: alloc_scalar_wrong_type.f90:14:5: error: cannot assign a value of type(u) to "a" of type(t)
