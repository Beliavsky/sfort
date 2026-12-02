program p
    implicit none
    type :: v
        real, allocatable :: x(:)
    end type v
    type :: vv
        type(v), allocatable :: y(:)
    end type vv
    type(vv) :: a(2)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ragged_three_levels.f90:9:18: error: arrays of structures whose components have ALLOCATABLE components of their own are not supported yet ("a%y%x")
