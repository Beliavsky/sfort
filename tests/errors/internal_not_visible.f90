module m
contains
    integer function f()
        f = g()
    contains
        integer function g()
            g = 1
        end function g
    end function f
end module m
program p
    use m
    implicit none
    print *, g()
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: internal_not_visible.f90:14:14: error: unknown function "g"; a function from a module needs a USE statement
