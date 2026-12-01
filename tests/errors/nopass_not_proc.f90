module m
    implicit none
    type :: t
        integer, nopass :: n = 0
    end type t
end module m
program p
    use m
    implicit none
    type(t) :: a
    print *, a%n
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: nopass_not_proc.f90:4:25: error: NOPASS is only for procedure pointer components
