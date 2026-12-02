module m
contains
    integer function f(x, y)
        integer, intent(inout) :: x
        integer, intent(in) :: y
        x = x + y
        f = x
    end function f
end module m
program p
    use m
    implicit none
    integer :: k = 1
    print *, f(k, k)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: function_out_twice.f90:14:16: error: "k" is passed to "f" twice, and argument "x" can change it
