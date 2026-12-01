module m
    implicit none
    type :: t
        integer :: v = 0
    end type t
end module m
program p
    use m
    implicit none
    class(t), allocatable :: a(:), b(:)
    allocate (a(2))
    b = a
    print *, size(b)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: class_array_assign.f90:12:5: error: assignment to the whole CLASS array "b" is not supported yet
