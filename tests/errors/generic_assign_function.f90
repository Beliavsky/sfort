module m
    implicit none
    type :: t
        integer :: a
    end type t
    interface assignment(=)
        module procedure set
    end interface
contains
    type(t) function set(r)
        real, intent(in) :: r
        set = t(int(r))
    end function set
end module m
program p
    use m
    implicit none
    type(t) :: x
    x = 2.5
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: generic_assign_function.f90:6:5: error: "set" in ASSIGNMENT(=) must be a subroutine of two arguments
