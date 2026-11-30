module m
    implicit none
contains
    pure integer function f(x)
        integer, intent(in) :: x
        f = x
    end function f
end module m
program p
    use m, only: g
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: function_onlymissing.f90:10:18: error: module "m" has no entity named "g"
