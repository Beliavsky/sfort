module m
    implicit none
    type :: t
        integer :: n = 0
    contains
        generic :: g => a, b
    end type t
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: tbp_generic.f90:6:9: error: GENERIC type-bound procedures are not supported yet
