program p
    implicit none
    type :: t
        real :: x
    contains
    end type t
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: type_type_bound.f90:5:5: error: type-bound procedures are not supported yet
