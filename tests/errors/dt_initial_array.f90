program p
    implicit none
    type :: t
        integer :: i
    end type t
    type(t) :: v(2) = t(1)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: dt_initial_array.f90:6:17: error: initial values of arrays of derived type are not supported yet
