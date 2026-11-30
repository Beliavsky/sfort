module m
    implicit none
    private
    public :: f
    integer, parameter :: hidden = 3
contains
    pure integer function f(x)
        integer, intent(in) :: x
        f = x + g()
    end function f
    pure integer function g()
        g = hidden
    end function g
end module m
program p
    use m
    implicit none
    print *, g()
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: access_private_used.f90:18:14: error: unknown function "g" ("g" is PRIVATE in module "m")
