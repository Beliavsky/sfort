module m
    implicit none
    type :: t
        integer :: n = 0
    contains
        procedure :: get
        procedure :: get
    end type t
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: tbp_binding_twice.f90:7:22: error: binding "get" is given twice
