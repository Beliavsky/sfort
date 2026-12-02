program p
    implicit none
    type :: v
        real, allocatable :: x(:)
    end type v
    type(v) :: a(3)
    integer :: i
    print *, (a(i)%x, i = 1, 3)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ragged_implied_do.f90:8:14: error: an ALLOCATABLE component of an element of an array of structures in an implied DO is not supported yet
