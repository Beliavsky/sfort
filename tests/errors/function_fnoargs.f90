module m
    implicit none
contains
    pure integer function f(x)
        integer, intent(in) :: x
        f = x
    end function f
end module m
program p
    use m
    integer :: k
    k = f
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: function_fnoargs.f90:12:9: error: "f" is a function; call it with arguments, as in f(...)
