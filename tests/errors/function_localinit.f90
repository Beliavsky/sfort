module m
    implicit none
contains
    pure integer function f(x)
        integer, intent(in) :: x
        integer :: k = 0
        f = x + k
    end function f
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: function_localinit.f90:6:20: error: local variable "k" of pure function "f" cannot have an initializer or SAVE, which would keep its value between calls
