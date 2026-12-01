module m
    implicit none
    type :: t
        integer :: n = 0
    contains
        procedure :: get
    end type t
contains
    integer function get(k)
        integer, intent(in) :: k
        get = k
    end function get
end module m
program p
    use m
    implicit none
    type(t) :: x
    print *, x%get()
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: tbp_bad_pass.f90:18:16: error: the passed-object argument "k" of "get" must be a scalar of type(t)
