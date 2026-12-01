module m
    implicit none
    type :: t
        integer :: n = 0
    end type t
end module m
program p
    use m
    implicit none
    class(t) :: x
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: tbp_class_local.f90:10:17: error: CLASS is supported only for dummy arguments yet; declare "x" with TYPE
