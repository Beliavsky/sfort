module m
contains
    integer function f(x)
        integer, intent(out) :: x
        f = x
    end function f
end module m
program p
    use m
    implicit none
    integer :: k = 1
    print *, f(k)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: function_out_undefined.f90:5:9: error: variable "x" is used before it is defined
