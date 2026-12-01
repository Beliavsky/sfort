module m
    implicit none
    type :: t
        integer :: n = 0
    contains
        procedure :: get => fetch
    end type t
end module m
program p
    use m
    implicit none
    type(t) :: x
    print *, x%get()
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: tbp_missing_proc.f90:13:16: error: procedure "fetch", bound to "get" of type(t), is not a procedure of the module that defines the type
